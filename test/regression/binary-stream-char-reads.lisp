;;; READ-SEQUENCE into a string and READ-CHAR-NO-HANG on a byte stream signal a type error.

(deftest binary-stream.read-sequence-string
  (let ((f (regression-temp-file "bsc.bin")))
    (with-open-file (o f :direction :output :if-exists :supersede :element-type '(unsigned-byte 8))
      (write-byte 65 o) (write-byte 66 o))
    (unwind-protect
         (list (handler-case (with-open-file (s f :element-type '(unsigned-byte 8))
                               (read-sequence (make-string 2) s))
                 (type-error () :err))
               (handler-case (with-open-file (s f :element-type '(unsigned-byte 8))
                               (read-char-no-hang s))
                 (type-error () :err))
               (with-open-file (s f :element-type '(unsigned-byte 8))
                 (let ((v (make-array 2 :element-type '(unsigned-byte 8))))
                   (list (read-sequence v s) (aref v 0))))
               (with-open-file (s f)
                 (list (read-sequence (make-string 2) s))))
      (delete-file f)))
  (:err :err (2 65) (2)))

;;; An empty range does not touch the stream, so it is not a type error on a byte stream, and
;;; the same ranges read nothing from a character stream or into a list / byte vector.
(deftest binary-stream.read-sequence-empty-range
  (let ((f (regression-temp-file "bsc2.bin")))
    (with-open-file (o f :direction :output :if-exists :supersede :element-type '(unsigned-byte 8))
      (write-byte 65 o) (write-byte 66 o))
    (unwind-protect
         (flet ((bytes (thunk) (with-open-file (s f :element-type '(unsigned-byte 8)) (funcall thunk s)))
                (chars (thunk) (with-open-file (s f) (funcall thunk s))))
           (list (bytes (lambda (s) (read-sequence (make-string 0) s)))
                 (bytes (lambda (s) (read-sequence (make-string 5) s :start 2 :end 2)))
                 (bytes (lambda (s) (read-sequence (make-string 3) s :start 3)))
                 (bytes (lambda (s) (read-sequence (make-list 3) s :start 3)))
                 (bytes (lambda (s) (read-sequence (make-list 3) s :start 1 :end 1)))
                 (bytes (lambda (s) (read-sequence (make-array 0 :element-type '(unsigned-byte 8)) s)))
                 (chars (lambda (s) (read-sequence (make-string 3) s :start 3)))
                 (chars (lambda (s) (read-sequence (make-list 3) s :start 3)))
                 (chars (lambda (s) (read-sequence (make-array 3 :element-type '(unsigned-byte 8)) s :start 3)))
                 (chars (lambda (s) (read-sequence (make-array 0 :element-type '(unsigned-byte 8)) s)))
                 (chars (lambda (s) (read-sequence (make-list 2) s)))))
      (delete-file f)))
  (0 2 3 3 1 0 3 3 3 0 2))
