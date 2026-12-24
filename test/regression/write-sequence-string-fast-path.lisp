;;; WRITE-SEQUENCE of a string to a string output stream writes the range of the string's own characters: no
;;; copy of the whole string (a string held as a character array made one), no substring, and with :START and
;;; :END (one or both, once each) no argument array and no keyword scan. cl-who's ESCAPE-STRING makes one such call
;;; per piece of every escaped string. The allocation bound is per call; the rest compare the output with the
;;; text the same range of the string is, over every bound combination, and keep the errors.

(defun wsf-bytes () (dotnet:static "System.GC" "GetAllocatedBytesForCurrentThread"))

(defun wsf-per-call (fn)
  (funcall fn)
  (let ((best nil))
    (dotimes (run 5)
      (let ((b0 (wsf-bytes)))
        (dotimes (i 1000) (funcall fn))
        (let ((d (- (wsf-bytes) b0)))
          (when (or (null best) (< d best)) (setq best d)))))
    (/ best 1000.0)))

(defvar *wsf-out* (make-string-output-stream))
(defvar *wsf-text* "item <12> & co")
(defun wsf-built (n)
  (let ((s (make-string n)))
    (dotimes (i n s) (setf (char s i) (code-char (+ 97 (mod i 26)))))))
(defvar *wsf-big* (wsf-built 2000))

(defun wsf-call-1 () (write-sequence *wsf-text* *wsf-out* :start 0 :end 5) (get-output-stream-string *wsf-out*))
(defun wsf-call-2 () (write-sequence *wsf-text* *wsf-out* :start 2) (get-output-stream-string *wsf-out*))
(defun wsf-call-3 () (write-sequence *wsf-big* *wsf-out* :start 1 :end 4) (get-output-stream-string *wsf-out*))
(defun wsf-call-4 () (write-sequence *wsf-big* *wsf-out*) (get-output-stream-string *wsf-out*))

(deftest-compiled-only write-sequence-string-fast-path.allocation
  ;; the result string and its holder (about 64 B) and nothing for the call; before, 168 B with the keywords, and a
  ;; 4 KB copy of the 2000-character string for every call
  (list (< (wsf-per-call #'wsf-call-1) 110)
        (< (wsf-per-call #'wsf-call-2) 140)
        (< (wsf-per-call #'wsf-call-3) 110)
        (< (wsf-per-call #'wsf-call-4) 4400))
  (t t t t))

(defun wsf-out (fn)
  (let ((s (make-string-output-stream)))
    (funcall fn s)
    (get-output-stream-string s)))

(deftest write-sequence-string-fast-path.every-bound-combination
  (let ((bad nil))
    (dolist (text (list "" "a" "abcdef" (wsf-built 7)
                        (coerce "abcdef" 'simple-base-string)
                        (let ((fp (make-array 8 :element-type 'character :adjustable t :fill-pointer 0)))
                          (loop for c across "abcdef" do (vector-push-extend c fp))
                          fp)))
      (let ((n (length text)))
        (loop for s from 0 to n do
          (loop for e from s to n do
            (let ((want (subseq text s e)))
              (unless (and (string= want (wsf-out (lambda (o) (write-sequence text o :start s :end e))))
                           (string= want (wsf-out (lambda (o) (write-sequence text o :end e :start s))))
                           (string= (subseq text s) (wsf-out (lambda (o) (write-sequence text o :start s))))
                           (string= (subseq text 0 e) (wsf-out (lambda (o) (write-sequence text o :end e))))
                           (string= (subseq text s) (wsf-out (lambda (o) (write-sequence text o :start s :end nil)))))
                (push (list text s e) bad)))))))
    bad)
  nil)

(deftest write-sequence-string-fast-path.other-sequences-and-streams
  (list (wsf-out (lambda (o) (write-sequence (list #\a #\b #\c) o :start 1)))
        (wsf-out (lambda (o) (write-sequence (vector #\x #\y #\z) o :end 2)))
        (wsf-out (lambda (o) (write-sequence "abc" o) (write-sequence "def" o :start 1 :end 2)))
        (with-output-to-string (s) (write-sequence "ab" s :start 0 :end 2) (write-sequence "" s))
        (let ((*standard-output* (make-string-output-stream)))
          (write-sequence "via-std" nil :start 4)
          (get-output-stream-string *standard-output*))
        (let ((s (make-string-output-stream)))
          (write-sequence "line" s)
          (write-sequence (string #\Newline) s)
          (fresh-line s)
          (write-sequence "x" s)
          (fresh-line s)
          (get-output-stream-string s))
        (let ((s (make-string-output-stream :element-type 'base-char)))
          (write-sequence "base" s :start 1)
          (get-output-stream-string s))
        (let ((str (make-array 3 :element-type 'character :adjustable t :fill-pointer 0)))
          (with-output-to-string (s str) (write-sequence "wxyz" s :start 1 :end 3))
          (copy-seq str))
        (let ((seq "kept")) (eq seq (write-sequence seq (make-string-output-stream) :start 1)))
        (let ((s (make-string-output-stream)))
          (write-sequence (concatenate 'string "u" (string (code-char 12354))) s)
          (map 'list #'char-code (get-output-stream-string s))))
  ("bc" "xy" "abce" "ab" "std" "line
x
" "ase" "xy" t (117 12354)))

(deftest write-sequence-string-fast-path.errors-and-files
  (let ((p (format nil "~A/wsf-~D.txt"
                   (string-right-trim "/\\" (dotnet:static "System.IO.Path" "GetTempPath"))
                   (random 1000000))))
    (unwind-protect
         (list (handler-case (write-sequence "abc" (make-string-output-stream) :start 4) (error () :error))
               (handler-case (write-sequence "abc" (make-string-output-stream) :end 4) (error () :error))
               (handler-case (write-sequence "abc" (make-string-output-stream) :start 2 :end 1) (error () :error))
               (handler-case (write-sequence "abc" (make-string-output-stream) :start -1) (error () :error))
               (handler-case (write-sequence "abc" (make-string-output-stream) :start 1 :zork 2) (error () :error))
               (handler-case (write-sequence "abc" (make-string-output-stream) :start 1 :start 2 :end 3) (error () :error))
               (let ((s (make-string-output-stream)))
                 (write-sequence "abc" s :start 1 :start 2 :end 3)
                 (get-output-stream-string s))
               (let ((s (make-string-output-stream))) (close s)
                 (handler-case (write-sequence "abc" s :start 1) (error () :error)))
               (progn (with-open-file (f p :direction :output :if-exists :supersede)
                        (write-sequence "hello world" f :start 6 :end 11)
                        (write-sequence (wsf-built 5) f))
                      (with-open-file (f p) (read-line f))))
      (when (probe-file p) (delete-file p))))
  (:error :error :error :error :error "abc" "bc" :error "worldabcde"))
