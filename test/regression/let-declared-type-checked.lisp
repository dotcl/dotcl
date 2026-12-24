;;; At the default safety the declared type of a LET / LET* / MULTIPLE-VALUE-BIND /
;;; DESTRUCTURING-BIND variable is checked against the value being bound, as a lambda
;;; parameter's declaration is (and as SBCL does).

(defmacro ldtc-err (form) `(handler-case ,form (type-error (c) (list :type-error (type-error-datum c)))))

(deftest-emitting-only let-declared-type-checked.let
  (list (ldtc-err (let ((a "x")) (declare (type fixnum a)) a))
        (ldtc-err (funcall (lambda (x) (let ((a x)) (declare (type fixnum a)) a)) "y"))
        (ldtc-err (funcall (lambda (x) (let ((a x)) (declare (type list a)) a)) 5))
        (ldtc-err (funcall (lambda (x) (let ((a x)) (declare (type (integer 0 10) a)) a)) 50)))
  ((:type-error "x") (:type-error "y") (:type-error 5) (:type-error 50)))

(deftest-emitting-only let-declared-type-checked.other-binders
  (list (ldtc-err (funcall (lambda (x) (let* ((a x)) (declare (type fixnum a)) a)) "s"))
        (ldtc-err (funcall (lambda (x) (multiple-value-bind (a) (values x) (declare (type fixnum a)) a)) "m"))
        (ldtc-err (funcall (lambda (x) (destructuring-bind (a) x (declare (type fixnum a)) a)) '("d"))))
  ((:type-error "s") (:type-error "m") (:type-error "d")))

(deftest-emitting-only let-declared-type-checked.parameter-is-checked
  (handler-case (funcall (lambda (a) (declare (type fixnum a)) a) "z")
    (type-error () :type-error))
  :type-error)
