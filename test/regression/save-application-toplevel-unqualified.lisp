;;; :toplevel given as a string with no package prefix names the symbol the reader would
;;; read in the package current when SAVE-APPLICATION is called, not one in COMMON-LISP
;;; (the program used to die at start with "Undefined function: MAIN"). A qualified
;;; string keeps its package.

(defvar *satu-ran* nil)

(defun satu-build-and-run (toplevel-string package-at-save)
  (let* ((tmp (format nil "~a/dotcl-satu-~a" (regression-temp-dir) (get-internal-real-time)))
         (src (format nil "~a/app.lisp" tmp))
         (out (format nil "~a/out.fasl" tmp)))
    (ensure-directories-exist (concatenate 'string tmp "/"))
    (with-open-file (s src :direction :output :if-exists :supersede)
      (format s "(defpackage :satu-pkg (:use :cl))~%(in-package :satu-pkg)~%(defun satu-main () (setq cl-user::*satu-ran* :satu-pkg))~%(in-package :cl-user)~%(defun satu-main2 () (setq *satu-ran* :cl-user))~%"))
    (setq *satu-ran* nil)
    (let ((*package* (find-package package-at-save)))
      (dotcl:save-application out :load src :toplevel toplevel-string))
    (load out)
    *satu-ran*))

(deftest-compiled-only save-application-toplevel-unqualified.current-package
  (satu-build-and-run "satu-main2" :cl-user)
  :cl-user)

(deftest-compiled-only save-application-toplevel-qualified-unchanged
  (satu-build-and-run "SATU-PKG::SATU-MAIN" :cl-user)
  :satu-pkg)
