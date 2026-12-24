;;; When methods apply to a call but none of them is primary, NO-PRIMARY-METHOD (DOTCL-MOP, as
;;; SB-PCL on SBCL) is called with the generic function and the arguments. Its default method signals
;;; the error the call has always signalled; a method a program defines on it decides what happens,
;;; and its value is the value of the call.

(defgeneric %npm-gf (x))
(defmethod %npm-gf :before ((x integer)) nil)
(defmethod %npm-gf :around ((x string)) (list :around (call-next-method)))

(defgeneric %npm-user (x y))
(defmethod %npm-user :after ((x integer) y) nil)

(deftest no-primary-method.default-error
  (let ((e (handler-case (%npm-gf 1) (error (c) c))))
    (list (typep e 'error)
          (search "No primary method for generic function" (princ-to-string e)) 
          (not (null (search "%NPM-GF" (princ-to-string e))))
          (typep (handler-case (%npm-gf 1.5) (error (c) c)) 'dotcl-mop::no-applicable-method-error)))
  (t 0 t t))

(deftest no-primary-method.is-a-generic-function
  (list (typep (fdefinition 'dotcl-mop:no-primary-method) 'generic-function)
        (handler-case (progn (funcall 'dotcl-mop:no-primary-method #'%npm-gf 1) :returned) (error () :error)))
  (t :error))

(defvar *npm-seen* nil)

(defmethod dotcl-mop:no-primary-method ((gf (eql #'%npm-user)) &rest args)
  (setq *npm-seen* (cons (generic-function-name gf) args))
  (list :recovered (length args)))

(deftest no-primary-method.user-method-decides
  (list (%npm-user 3 :b) *npm-seen* (multiple-value-list (%npm-user 4 :c))
        (handler-case (%npm-gf 1) (error () :still-an-error)))
  ((:recovered 2) (%npm-user 3 :b) ((:recovered 2)) :still-an-error))
