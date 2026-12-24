;;; CLHS ERROR: extra arguments are not allowed with a condition object.

(deftest error-condition-extra-args.type-error
  (handler-case
      (error (make-condition 'simple-error :format-control "x") :extra)
    (type-error (c) (list :type-error
                          (type-error-datum c)
                          (type-error-expected-type c)))
    (error (c) (list :other (type-of c))))
  (:type-error (:extra) null))

(deftest error-condition-extra-args.several
  (handler-case
      (error (make-condition 'simple-error :format-control "x") 1 2)
    (type-error (c) (type-error-datum c))
    (error (c) (list :other (type-of c))))
  (1 2))

(deftest error-condition-extra-args.condition-alone
  (handler-case
      (error (make-condition 'simple-error :format-control "x"))
    (simple-error (c) (simple-condition-format-control c)))
  "x")

(deftest error-condition-extra-args.simple-error-type
  (handler-case
      (error (make-condition 'simple-error :format-control "x") :extra)
    (type-error (c) (typep c 'error))
    (error () nil))
  t)

(deftest error-condition-extra-args.instance
  (handler-case
      (error (make-instance 'simple-error :format-control "x") :extra)
    (type-error (c) (list (type-error-datum c)
                          (type-error-expected-type c)))
    (error (c) (list :other (type-of c))))
  ((:extra) null))

(deftest error-condition-extra-args.cerror-uses-arguments
  (handler-case
      (cerror "report ~A" (make-condition 'simple-error :format-control "x")
              :continue-argument)
    (simple-error (c) (simple-condition-format-control c)))
  "x")

;;; Near-valid inputs that must keep working: the datum forms that do take arguments, and the
;;; sibling operators.
(define-condition eca-c (error) ((a :initarg :a :initform 0 :reader eca-a)))

(deftest error-condition-extra-args.valid-forms
  (list (handler-case (error "x ~a" 1) (simple-error (c) (apply #'format nil (simple-condition-format-control c) (simple-condition-format-arguments c))))
        (handler-case (error 'eca-c :a 3) (eca-c (c) (eca-a c)))
        (handler-case (error 'eca-c) (eca-c (c) (eca-a c)))
        (handler-case (error 'simple-error :format-control "f ~a" :format-arguments '(1))
          (simple-error (c) (apply #'format nil (simple-condition-format-control c) (simple-condition-format-arguments c))))
        (handler-case (error (make-condition 'eca-c :a 5)) (eca-c (c) (eca-a c)))
        (handler-case (cerror "go ~a" 'eca-c :a 9) (eca-c (c) (eca-a c)))
        (handler-case (cerror "go" "x ~a" 1) (simple-error (c) (simple-condition-format-arguments c)))
        (handler-case (warn "w~a" 1) (warning (c) (simple-condition-format-arguments c)))
        (handler-case (warn 'simple-warning :format-control "w") (warning () :warned))
        (handler-case (progn (signal 'eca-c :a 2) :not-handled) (condition (c) (eca-a c)))
        (signal "s ~a" 1)
        (handler-case (signal (make-condition 'eca-c :a 6)) (condition (c) (eca-a c))))
  ("x 1" 3 0 "f 1" 5 9 (1) (1) :warned 2 nil 6))

(deftest error-condition-extra-args.signal-and-warn
  (list (handler-case (signal (make-condition 'eca-c) 1)
          (type-error (c) (list (type-error-datum c) (type-error-expected-type c))))
        (handler-case (warn (make-condition 'simple-warning :format-control "w") 1)
          (type-error (c) (type-error-datum c) :type-error)))
  (((1) null) :type-error))
