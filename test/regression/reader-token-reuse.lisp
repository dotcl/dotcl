;;; The reader keeps the token it just finished and starts the next one from it, instead of allocating a
;;; token, its character list and the list's growing arrays for every symbol and number. The allocation
;;; bound is on a long list of symbols and numbers; the rest are reader behaviors that a reused token could
;;; get wrong (a token read while another is open, escapes, packages, numbers, readtable case).

(defun rtr-bytes () (dotnet:static "System.GC" "GetAllocatedBytesForCurrentThread"))

(defun rtr-allocation (text)
  (read (make-string-input-stream text))
  ;; three fresh streams, one read each: the smallest of the three measurements
  (let ((streams (list (make-string-input-stream text) (make-string-input-stream text)
                       (make-string-input-stream text))))
    (min-allocated-bytes-logged (lambda () (read (or (pop streams) (error "out of streams")))) 3)))

(defun rtr-list-text (n fmt)
  (with-output-to-string (o)
    (write-char #\( o)
    (dotimes (i n) (format o fmt i))
    (write-char #\) o)))

(deftest-compiled-only reader-token-reuse.long-list-allocates-little-per-element
  (let ((n 2000))
    ;; per element: the token's string, the symbol or fixnum, its cons and the list's growth; before, a token
    ;; object, its character list and arrays on top
    (list (< (/ (rtr-allocation (rtr-list-text n "sym~D ")) n) 220)
          (< (/ (rtr-allocation (rtr-list-text n "~D ")) n) 170)))
  (t t))

(defun rtr-read (text &rest args)
  (let ((*package* (find-package "CL-USER")) (*read-eval* t))
    (prin1-to-string (apply #'read-from-string text args))))

(defun rtr-error-p (text)
  (handler-case (progn (let ((*package* (find-package "CL-USER"))) (read-from-string text)) :no-error)
    (end-of-file () :eof)
    (reader-error () :reader-error)
    (error () :error)))

(deftest reader-token-reuse.values-of-many-kinds
  (list (rtr-read "(a bb ccc 1 22 333 1.5 -2 +3 1/2 -4/6 1e3 1.5d0 |x y| \\a :kw)")
        (rtr-read "(a #.(read-from-string \"bb\") c #.(list 'x 'y) d)")
        (rtr-read "|abc|def")
        (rtr-read "123456789012345678901234567890")
        (rtr-read "(22/7 1e-3 1d300 -0.0 1. +.5)")
        (rtr-read "(a #+(or) x #-(or) y d)")
        (rtr-read "#|a #|b|# c|# d")
        (rtr-read "" nil :eof)
        (rtr-read "cl:car")
        (rtr-read "(cl::car :kw cl-user::zork)"))
  ("(A BB CCC 1 22 333 1.5 -2 3 1/2 -2/3 1000.0 1.5d0 |x y| |a| :KW)"
   "(A BB C (X Y) D)"
   "|abcDEF|"
   "123456789012345678901234567890"
   "(22/7 0.001 1.0d300 -0.0 1 0.5)"
   "(A Y D)"
   "D"
   ":EOF"
   "CAR"
   "(CAR :KW ZORK)"))

(deftest reader-token-reuse.errors
  (list (rtr-error-p "(a b")
        (rtr-error-p "( . )")
        (rtr-error-p "(a . )")
        (rtr-error-p "(a . b c)")
        (rtr-error-p "nosuchpackagexx:foo")
        (rtr-error-p "cl:nosuchsymbolxx")
        (rtr-error-p "|abc")
        (rtr-error-p "#|never closed")
        (rtr-error-p "1e999")
        (rtr-error-p ")"))
  (:eof :reader-error :reader-error :reader-error :reader-error :reader-error :eof :eof :reader-error :reader-error))

(deftest reader-token-reuse.base-case-circle-and-rounding
  (list (let ((*read-base* 16)) (rtr-read "(ff 10 1.5 10. -a)"))
        (let ((*readtable* (copy-readtable)))
          (setf (readtable-case *readtable*) :invert)
          (mapcar (function symbol-name) (let ((*package* (find-package "CL-USER"))) (read-from-string "(hello Hello HELLO)"))))
        (let ((*readtable* (copy-readtable)))
          (setf (readtable-case *readtable*) :preserve)
          (mapcar (function symbol-name) (let ((*package* (find-package "CL-USER"))) (read-from-string "(Hello HELLO)"))))
        (let ((*readtable* (copy-readtable)))
          (setf (readtable-case *readtable*) :downcase)
          (mapcar (function symbol-name) (let ((*package* (find-package "CL-USER"))) (read-from-string "(HeLLo)"))))
        (let ((x (let ((*read-eval* nil)) (read-from-string "#1=(a b . #1#)"))))
          (list (car x) (cadr x) (eq x (cddr x))))
        (let ((x (read-from-string "(#2=(p) #2# #2#)"))) (list (eq (first x) (second x)) (eq (second x) (third x))))
        (= (read-from-string "0.1d0") 0.1d0)
        (= (let ((*read-default-float-format* 'double-float)) (read-from-string "123456789.123456789")) 123456789.12345679d0)
        (= (read-from-string "1.0e10") 1.0e10))
  ("(255 16 1.5 10 -10)"
   ("HELLO" "Hello" "hello")
   ("Hello" "HELLO")
   ("hello")
   (a b t)
   (t t)
   t t t))

(deftest reader-token-reuse.many-reads-on-one-stream
  (let ((s (make-string-input-stream "alpha 12 |two words| (x y) \"str\" 3.5 :k #\\a beta"))
        (*package* (find-package "CL-USER")))
    (loop for x = (read s nil :done) until (eq x :done) collect x))
  (ALPHA 12 |two words| (X Y) "str" 3.5 :K #\a BETA))
