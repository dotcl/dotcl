;;; DEFGENERIC of a name in a locked package signals the package-lock error before it touches
;;; the name: the standard function stays defined, and later DEFGENERICs work.

(deftest defgeneric-locked-name.car-stays-defined
  (list (handler-case (progn (eval '(defgeneric car (x))) :no-error)
          (error () :error))
        (car '(1 2))
        (fboundp 'car)
        (functionp (fdefinition 'car))
        (progn (eval '(defgeneric dgl-ok (x))) (eval '(defmethod dgl-ok ((x integer)) :int)) (dgl-ok 3)))
  (:error 1 t t :int))

(deftest defgeneric-locked-name.other-cl-functions
  (list (handler-case (progn (eval '(defgeneric cdr (x))) :no-error) (error () :error))
        (handler-case (progn (eval '(defgeneric length (x))) :no-error) (error () :error))
        (cdr '(1 2)) (length '(1 2 3)))
  (:error :error (2) 3))

(deftest defgeneric-locked-name.user-function-still-warns-and-redefines
  (progn
    (eval '(defun dgl-ordinary (x) x))
    (let ((w nil))
      (handler-bind ((warning (lambda (c) (setq w t) (muffle-warning c))))
        (eval '(defgeneric dgl-ordinary (x))))
      (eval '(defmethod dgl-ordinary ((x integer)) :generic))
      (list w (dgl-ordinary 1))))
  (t :generic))

;; A CL symbol that is a generic function already is let through, as SBCL does (a warning at
;; most): only a name that is not one is refused.
(deftest defgeneric-locked-name.existing-generic-function-is-let-through
  (loop for form in '((defgeneric print-object (o s)) (defgeneric documentation (x d))
                      (defgeneric make-instance (c &rest initargs))
                      (defgeneric initialize-instance (i &rest initargs))
                      (defgeneric shared-initialize (i slots &rest initargs))
                      (defgeneric describe-object (o s)) (defgeneric class-name (c))
                      (defgeneric add-method (g m)) (defgeneric no-applicable-method (g &rest args))
                      (defgeneric slot-missing (c i n op &optional v))
                      (defgeneric change-class (i c &rest initargs))
                      (defgeneric update-instance-for-different-class (p c &rest initargs)))
        collect (handler-case (let ((*error-output* (make-broadcast-stream))) (eval form) :ok)
                  (error () :error)))
  (:ok :ok :ok :ok :ok :ok :ok :ok :ok :ok :ok :ok))

(deftest defgeneric-locked-name.print-object-still-works
  (progn
    (eval '(defgeneric print-object (o s)))
    (eval '(defclass dgl-zz () ()))
    (eval '(defmethod print-object ((o dgl-zz) s) (write-string "#<zz!>" s)))
    (list (princ-to-string (make-instance 'dgl-zz)) (princ-to-string 12)))
  ("#<zz!>" "12"))

(deftest defgeneric-locked-name.non-generic-functions-are-refused
  (list (handler-case (progn (eval '(defgeneric list (x))) :no-error) (error () :error))
        (handler-case (progn (eval '(defgeneric + (x))) :no-error) (error () :error))
        (list 1 2) (+ 1 2) (cdr '(1 2)))
  (:error :error (1 2) 3 (2)))

;; a special operator or a macro is a PROGRAM-ERROR (CLHS), as before the lock check existed
(deftest defgeneric-locked-name.special-operator-and-macro-are-program-errors
  (list (handler-case (progn (eval '(defgeneric if (x))) :no-error) (program-error () :program-error) (error () :other))
        (handler-case (progn (eval '(defgeneric when (x))) :no-error) (program-error () :program-error) (error () :other))
        (handler-case (progn (eval '(defgeneric quote (x))) :no-error) (program-error () :program-error) (error () :other)))
  (:program-error :program-error :program-error))
