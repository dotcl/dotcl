;;; Dispatch macro numeric arguments are exact integers, readtable arguments are checked,
;;; and SET-DISPATCH-MACRO-CHARACTER accepts NIL as SET-MACRO-CHARACTER does.

(defun rta-reader (s c n) (declare (ignore s c)) (list :n n))

;;; A source text built from a number, so no literal reader label with a big number sits in this file.
(defun rta-text (control &rest args) (apply #'format nil control args))

(defmacro rta-with-table (&body body)
  `(let ((*readtable* (copy-readtable nil)))
     (set-dispatch-macro-character #\# #\a #'rta-reader)
     ,@body))

(deftest readtable-arguments.numeric-argument-exact
  (rta-with-table
    (list (read-from-string "#a")
          (read-from-string "#0a")
          (read-from-string "#12a")
          (read-from-string "#2147483647a")
          (read-from-string "#2147483648a")
          (read-from-string "#4294967297a")
          (read-from-string "#99999999999a")
          (read-from-string "#18446744073709551616a")))
  ((:n nil) (:n 0) (:n 12) (:n 2147483647) (:n 2147483648) (:n 4294967297)
   (:n 99999999999) (:n 18446744073709551616)))

(deftest readtable-arguments.builtin-small-arguments-work
  (list (read-from-string "#3r10") (read-from-string "#36rz") (read-from-string "#3*101")
        (coerce (read-from-string "#2(1 2)") (quote list)) (read-from-string "#1=(a)")
        (array-dimensions (read-from-string "#2a((1 2) (3 4))"))
        (read-from-string "#*101") (read-from-string "#x1f"))
  (3 35 #*101 (1 2) (a) (2 2) #*101 31))

(deftest readtable-arguments.builtin-huge-argument-is-a-reader-error
  (list (handler-case (read-from-string "#4294967298r10") (reader-error () :err))
        (handler-case (read-from-string (rta-text "#~D*1" 4294967297)) (reader-error () :err))
        (handler-case (read-from-string (rta-text "#~D(1)" 4294967297)) (reader-error () :err))
        (read-from-string (rta-text "#+nil #~D(1) 5" 4294967297)))
  (:err :err :err 5))

(deftest readtable-arguments.checked
  (list (handler-case (copy-readtable 5) (type-error () :err))
        (handler-case (copy-readtable nil 5) (type-error () :err))
        (handler-case (get-macro-character #\a 5) (type-error () :err))
        (handler-case (get-macro-character 5) (type-error () :err))
        (handler-case (get-dispatch-macro-character #\# #\a 5) (type-error () :err))
        (handler-case (set-macro-character #\a #'identity nil 5) (type-error () :err))
        (handler-case (set-dispatch-macro-character #\# #\b #'identity 5) (error () :err))
        (handler-case (make-dispatch-macro-character #\a nil 5) (type-error () :err))
        (handler-case (set-syntax-from-char #\a #\b 5) (type-error () :err))
        (handler-case (set-syntax-from-char #\a #\b (copy-readtable nil) 5) (type-error () :err)))
  (:err :err :err :err :err :err :err :err :err :err))

(deftest readtable-arguments.nil-and-valid-arguments
  (list (readtablep (copy-readtable nil))
        (readtablep (copy-readtable nil nil))
        (readtablep (copy-readtable *readtable* (copy-readtable nil)))
        (functionp (get-macro-character #\( nil))
        (functionp (get-dispatch-macro-character #\# #\\ nil))
        (functionp (get-dispatch-macro-character #\# #\\ (copy-readtable nil))))
  (t t t t t t))

(deftest readtable-arguments.nil-dispatch-function
  (let ((*readtable* (copy-readtable nil)))
    (list (set-dispatch-macro-character #\# #\a #'rta-reader)
          (not (null (get-dispatch-macro-character #\# #\a)))
          (set-dispatch-macro-character #\# #\a nil)
          (get-dispatch-macro-character #\# #\a)
          (handler-case (read-from-string "#a") (error () :err))))
  (t t t nil :err))

;;; A #n= / #n# label is an integer of any size.
(deftest readtable-arguments.big-share-labels
  (list (let ((x (read-from-string (rta-text "(#~D=(17) #~0@*~D#)" 123456789123456789))))
          (and (eq (car x) (cadr x)) x))
        (let ((x (read-from-string (rta-text "(#~D=(1) #~D=(2) #~0@*~D# #~1@*~D#)" 99999999999999999999999 99999999999999999999998))))
          (list (eq (first x) (third x)) (eq (second x) (fourth x)) (eq (first x) (second x))))
        (let ((x (read-from-string (rta-text "#~D=(a . #~0@*~D#)" 4294967296))))
          (eq x (cdr x)))
        (handler-case (read-from-string (rta-text "#~D#" 12345678912345678912)) (reader-error () :err)))
  (((17) (17)) (t t nil) t :err))
