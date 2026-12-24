;;; At SAFETY 3 a THE with a (FUNCTION ...) type checks that the value is a function: a
;;; function type's argument and value types cannot be tested at run time.

(defun %s3f-outcome (thunk)
  (handler-case (list :ok (funcall thunk))
    (type-error () (list :type-error))))

(defmacro %s3f-call (lambda-form &rest args)
  `(%s3f-outcome (lambda () (funcall (compile nil ',lambda-form) ,@args))))

(deftest-emitting-only safety3-the-function-type.single
  (list (%s3f-call (lambda (f) (declare (optimize (safety 3)))
                     (funcall (the (function (t t) boolean) f) 1 2))
                   #'<)
        (%s3f-call (lambda (f) (declare (optimize (safety 3)))
                     (the (function (t t) boolean) f))
                   5))
  ((:ok t) (:type-error)))

(deftest-emitting-only safety3-the-function-type.values-and-or
  (list (%s3f-call (lambda (f) (declare (optimize (safety 3)))
                     (functionp (the (values (function (t) t) &optional) f)))
                   #'identity)
        (%s3f-call (lambda (f) (declare (optimize (safety 3)))
                     (the (or null (function (t) t)) f))
                   nil)
        (%s3f-call (lambda (f) (declare (optimize (safety 3)))
                     (the (or null (function (t) t)) f))
                   7))
  ((:ok t) (:ok nil) (:type-error)))
