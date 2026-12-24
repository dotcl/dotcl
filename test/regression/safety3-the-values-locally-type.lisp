;;; At SAFETY 3 a THE with a VALUES type checks each value, and a free type declaration of a
;;; lexical variable in LOCALLY is checked on entry. Default safety trusts both.

(defun %s3-outcome (thunk)
  (handler-case (list :ok (funcall thunk))
    (type-error () (list :type-error))))

(defmacro %s3-call (lambda-form &rest args)
  `(%s3-outcome (lambda () (funcall (compile nil ',lambda-form) ,@args))))

(deftest-emitting-only safety3-the-values.errors
  (list (%s3-call (lambda (x) (declare (optimize (safety 3))) (the (values fixnum &optional) x)) "a")
        (%s3-call (lambda (x) (declare (optimize (safety 3))) (the (values fixnum fixnum) (values x "b"))) 1)
        (%s3-call (lambda (x) (declare (optimize (safety 3))) (the (values fixnum fixnum) x)) 1)
        (%s3-call (lambda (x) (declare (optimize (safety 3))) (the (values fixnum &rest fixnum) (values x 1 "c"))) 1)
        (%s3-call (lambda (x) (declare (optimize (safety 3))) (the (values fixnum &optional string) (values x 3))) 1))
  ((:type-error) (:type-error) (:type-error) (:type-error) (:type-error)))

(deftest-emitting-only safety3-the-values.valid
  (list (%s3-call (lambda (x) (declare (optimize (safety 3))) (the (values fixnum &optional) x)) 5)
        (%s3-call (lambda (x) (declare (optimize (safety 3))) (multiple-value-list (the (values fixnum string) (values x "a")))) 1)
        (%s3-call (lambda (x) (declare (optimize (safety 3))) (the (values fixnum &optional string) (values x))) 1)
        (%s3-call (lambda (x) (declare (optimize (safety 3))) (the (values fixnum &rest t) (values x "b" 2))) 1)
        (%s3-call (lambda (x) (declare (optimize (safety 3))) (the (values fixnum) (values x 3 4))) 1)
        (%s3-call (lambda (x) (the (values fixnum &optional) x)) "a"))
  ((:ok 5) (:ok (1 "a")) (:ok 1) (:ok 1) (:ok 1) (:ok "a")))

(deftest-emitting-only safety3-locally-type.checked
  (list (%s3-call (lambda (x) (declare (optimize (safety 3))) (locally (declare (type fixnum x)) x)) "a")
        (%s3-call (lambda (x) (declare (optimize (safety 3))) (locally (declare (fixnum x)) x)) 1.5)
        (%s3-call (lambda (x) (declare (optimize (safety 3))) (locally (declare (type fixnum x)) x)) 7)
        (%s3-call (lambda (x) (declare (optimize (safety 3))) (locally (declare (type (or null string) x)) x)) nil)
        (%s3-call (lambda (x) (locally (declare (type fixnum x)) x)) "a"))
  ((:type-error) (:type-error) (:ok 7) (:ok nil) (:ok "a")))
