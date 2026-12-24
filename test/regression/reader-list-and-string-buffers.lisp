;;; The list reader chains the cells as they are read (no List<T> and its growing arrays per list), a string
;;; is read into a buffer the reader keeps (no StringBuilder per string), and a token that cannot start a number
;;; in base 10 is not run through the number parsers. The allocation bounds are on lists of small lists, strings
;;; and nested lists; the rest are the boundaries the same code could get wrong.

(defun rlb-bytes () (dotnet:static "System.GC" "GetAllocatedBytesForCurrentThread"))

(defun rlb-allocation (text)
  (read (make-string-input-stream text))
  ;; three fresh streams, one read each: the smallest of the three measurements
  (let ((streams (list (make-string-input-stream text) (make-string-input-stream text)
                       (make-string-input-stream text))))
    (min-allocated-bytes-logged (lambda () (read (or (pop streams) (error "out of streams")))) 3)))

(defun rlb-text (n fmt)
  (with-output-to-string (o)
    (write-char #\( o)
    (dotimes (i n) (format o fmt i))
    (write-char #\) o)))

(deftest-compiled-only reader-list-and-string-buffers.allocation-per-element
  (let ((n 2000))
    ;; per element: three cons cells and three fixnums (about 170 bytes); before, a List<T> and its arrays on top
    (list (< (/ (rlb-allocation (rlb-text n "(1 2 ~D) ")) n) 260)
          ;; a string and its holder; before, a StringBuilder and its chunk on top
          (< (/ (rlb-allocation (rlb-text n "\"item-~D\" ")) n) 140)
          (< (/ (rlb-allocation (rlb-text n "(a (b ~D) c) ")) n) 450)))
  (t t t))

(defun rlb-read (text &rest args)
  (let ((*package* (find-package "CL-USER")) (*read-eval* t))
    (prin1-to-string (apply #'read-from-string text args))))

(defun rlb-wide (&rest codes) (coerce (mapcar #'code-char codes) 'string))

(deftest reader-list-and-string-buffers.lists
  (list (rlb-read "()")
        (rlb-read "(a)")
        (rlb-read "(a . b)")
        (rlb-read "(a b . c)")
        (rlb-read "(a b . (c d))")
        (rlb-read "(a . (b . (c)))")
        (rlb-read "((a) (b (c)) ())")
        (rlb-read "(a #+(or) skipped b #-(or) c)")
        (rlb-read "(a . #+(or) x b)")
        (rlb-read "(a #|c|# b)")
        (let ((x (read-from-string "#1=(a b . #1#)"))) (list (car x) (cadr x) (eq x (cddr x))))
        (rlb-read "'(a . b)")
        (length (read-from-string (rlb-text 5000 "~D "))))
  ("NIL" "(A)" "(A . B)" "(A B . C)" "(A B C D)" "(A B C)" "((A) (B (C)) NIL)" "(A B C)" "(A . B)" "(A B)"
   (a b t) "'(A . B)" 5000))

(deftest reader-list-and-string-buffers.strings
  (let* ((long (make-string 5000 :initial-element #\x))
         (mid (make-string 100 :initial-element #\y)))
    (list (rlb-read "\"\"")
          (rlb-read "\"abc\"")
          (rlb-read "\"a\\\"b\\\\c\"")
          (rlb-read "\"a\\bc\"")
          (length (read-from-string (format nil "\"~A\"" long)))
          (length (read-from-string (format nil "\"~A\"" mid)))
          (mapcar #'length (read-from-string (format nil "(\"~A\" \"~A\" \"~A\" \"\")" long mid "z")))
          (mapcar #'char-code (coerce (read-from-string (format nil "\"~A\"" (rlb-wide #x3042 #xD83D #xDE00 #x65E5))) 'list))
          (let ((s (read-from-string "\"abc\"")))
            (setf (char s 1) #\Z)
            (list s (read-from-string "\"abc\"")))))
  ("\"\"" "\"abc\"" "\"a\\\"b\\\\c\"" "\"abc\"" 5000 100 (5000 100 1 0) (#x3042 #xD83D #xDE00 #x65E5)
   ("aZc" "abc")))

(deftest reader-list-and-string-buffers.symbols-and-numbers-in-base-10
  (list (rlb-read "(e5 d f1 +a -a - 1+ 1- a1 1a)")
        (rlb-read "(+1 -1 .5 -.5 +.5 1. 1.5 1e5 1.5e2 1d0 22/7 -3/4 +0)")
        (rlb-read "(1.2.3 1/2/3 1e 1e+ +. -. 1x)")
        (let ((*read-base* 16)) (rlb-read "(ff FF a 1f -b +c 10)"))
        (let ((*read-base* 36)) (rlb-read "(zz z)"))
        (let ((*read-base* 8)) (rlb-read "(17 18 1e1)"))
        (let ((*read-base* 2)) (rlb-read "(101 102 a)"))
        (let ((*read-base* 10)) (rlb-read "(10. 10 |10| \\10)")))
  ("(E5 D F1 +A -A - 1+ 1- A1 |1A|)"
   "(1 -1 0.5 -0.5 0.5 1 1.5 100000.0 150.0 1.0d0 22/7 -3/4 0)"
   "(|1.2.3| |1/2/3| |1E| 1E+ +. -. |1X|)"
   "(255 255 10 31 -11 12 16)"
   "(1295 35)"
   "(15 |18| 10.0)"
   "(5 |102| A)"
   "(10 10 |10| |10|)"))

(deftest reader-list-and-string-buffers.errors-and-eof
  (flet ((err (text)
           (handler-case (progn (let ((*package* (find-package "CL-USER"))) (read-from-string text)) :no-error)
             (end-of-file () :eof)
             (reader-error () :reader-error)
             (error () :error))))
    (list (err "(a b") (err "(a . ") (err "( . )") (err "(a . b c)") (err "(. a)") (err "\"abc") (err "\"abc\\")
          (err ".") (err "..") (err "(a . . b)") (err ")") (err "")))
  (:eof :eof :reader-error :reader-error :reader-error :eof :eof :reader-error :reader-error :reader-error :reader-error :eof))

(deftest reader-list-and-string-buffers.reads-on-one-stream-and-nested
  (let ((s (make-string-input-stream "(1 2) \"s1\" (a . b) \"s2\" x (\"p\" (\"q\") . r)"))
        (*package* (find-package "CL-USER")))
    (list (loop for x = (read s nil :done) until (eq x :done) collect x)
          (let ((*read-eval* t)) (read-from-string "(\"a\" #.(read-from-string \"(\\\"b\\\" (c . d))\") \"e\")"))))
  (((1 2) "s1" (a . b) "s2" x ("p" ("q") . r))
   ("a" ("b" (c . d)) "e")))
