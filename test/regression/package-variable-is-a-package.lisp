;;; *PACKAGE* always holds a package: assigning anything else is a type-error, whichever way it is
;;; assigned, and the old value stays.

(defun %pve-error-p (thunk)
  (let ((old *package*))
    (prog1 (handler-case (progn (funcall thunk) nil) (type-error () t))
      (unless (eq *package* old) (setf *package* old)))))

(deftest package-variable.non-package-is-an-error
  (let ((old *package*))
    (list (%pve-error-p (lambda () (setf *package* 1)))
          (%pve-error-p (lambda () (setf *package* :cl-user)))
          (%pve-error-p (lambda () (setf *package* nil)))
          (%pve-error-p (lambda () (setq *package* "CL-USER")))
          (%pve-error-p (lambda () (set '*package* 5)))
          (%pve-error-p (lambda () (let ((*package* *package*)) (setf *package* 3))))
          (eq *package* old)))
  (t t t t t t t))

(deftest package-variable.packages-still-assignable
  (let ((old *package*))
    (prog1 (list (progn (setf *package* (find-package :cl)) (package-name *package*))
                 (let ((*package* (find-package :keyword))) (setf *package* (find-package :cl-user)) (package-name *package*))
                 (progn (in-package :cl-user) (package-name *package*))
                 (progn (setq *package* old) (eq *package* old)))
      (setf *package* old)))
  ("COMMON-LISP" "COMMON-LISP-USER" "COMMON-LISP-USER" t))

;;; A SETQ in compiled code takes the same check (the emit-free build has no compiler to test it with).
(deftest-emitting-only package-variable.compiled-setq
  (let ((old *package*))
    (list (%pve-error-p (funcall (compile nil '(lambda () (lambda () (setq *package* 7))))))
          (eq *package* old)))
  (t t))
