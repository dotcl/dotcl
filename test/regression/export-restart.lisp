;;; EXPORT of a symbol that is not accessible in the package is a correctable error: CONTINUE
;;; imports the symbol, which is then exported (CLHS EXPORT).

(defpackage :pve-b (:use))

(deftest export-restart.continue-imports
  (list (handler-bind ((error (lambda (c) (let ((r (find-restart 'continue c))) (when r (invoke-restart r))))))
          (export 'cl-user::pve-ex3 :pve-b))
        (multiple-value-list (find-symbol "PVE-EX3" :pve-b))
        (eq (find-symbol "PVE-EX3" :pve-b) 'cl-user::pve-ex3)
        (symbol-package 'cl-user::pve-ex3))
  (t (cl-user::pve-ex3 :external) t #.(find-package :cl-user)))

(deftest export-restart.restart-exists-and-unhandled-is-an-error
  (list (block b (handler-bind ((package-error (lambda (c) (return-from b (and (find-restart 'continue c) t)))))
                   (export 'cl-user::pve-ex4 :pve-b) nil))
        (handler-case (progn (export 'cl-user::pve-ex5 :pve-b) :no-error) (package-error () :error))
        (multiple-value-list (find-symbol "PVE-EX5" :pve-b)))
  (t :error (nil nil)))

(deftest export-restart.accessible-symbols-unchanged
  (progn (intern "PVE-OWN" :pve-b)
         (list (export (find-symbol "PVE-OWN" :pve-b) :pve-b)
               (nth-value 1 (find-symbol "PVE-OWN" :pve-b))))
  (t :external))
