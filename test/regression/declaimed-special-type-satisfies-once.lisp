;;; A SATISFIES predicate of a proclaimed type runs once per check, also for a constant value in EVAL
;;; (the compiler used to ask a user type about a constant while compiling, and the run-time check asked again).

(defvar *dsso-calls* 0)
(defun %dsso-counted-p (x) (incf *dsso-calls*) (stringp x))
(deftype %dsso-counted () '(satisfies %dsso-counted-p))
(defvar *dsso-cnt* "s")
(declaim (type %dsso-counted *dsso-cnt*))

(defun %dsso-outcome (thunk)
  (handler-case (list :ok (funcall thunk))
    (type-error () (list :type-error))))

(deftest declaimed-special-type-satisfies-once.calls
  (let ((out '()))
    (dolist (form '((setq *dsso-cnt* "x") (setq *dsso-cnt* 5)
                    (let ((*dsso-cnt* "y")) *dsso-cnt*) (let ((*dsso-cnt* 6)) *dsso-cnt*)
                    (set '*dsso-cnt* 7)))
      (setq *dsso-calls* 0)
      (push (list (car (%dsso-outcome (lambda () (eval form)))) *dsso-calls*) out))
    (nreverse out))
  ((:ok 1) (:type-error 1) (:ok 1) (:type-error 1) (:type-error 1)))
