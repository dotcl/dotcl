;;; A package-inferred system whose directory was pushed onto asdf:*central-registry* after ASDF was
;;; loaded: its secondary systems ("pkg/sub") are found by the package-inferred search. The bundled
;;; contrib search function must not answer "pkg/sub" with pkg.asd ahead of that search.

(require "asdf")

(defun %apir-write (path text)
  (with-open-file (s path :direction :output :if-exists :supersede)
    (write-string text s)))

(defun %apir-make-tree ()
  (let* ((root (format nil "~a/dotcl-apir-~a/" (string-right-trim "/" (namestring (uiop:temporary-directory)))
                       (random 1000000000)))
         (dir (concatenate 'string root "apir-pkg/")))
    (ensure-directories-exist dir)
    (%apir-write (concatenate 'string dir "apir-pkg.asd")
                 "(defsystem \"apir-pkg\" :class :package-inferred-system :depends-on (\"apir-pkg/sub\"))")
    (%apir-write (concatenate 'string dir "sub.lisp")
                 "(uiop:define-package :apir-pkg/sub (:use :cl))")
    dir))

(deftest asdf-package-inferred-registry.secondary-system-found
  (let ((dir (%apir-make-tree)))
    (push (pathname dir) asdf:*central-registry*)
    (let ((s (asdf:find-system "apir-pkg/sub" nil)))
      (and s (equal (asdf:component-name s) "apir-pkg/sub") t)))
  t)

(deftest asdf-package-inferred-registry.bundled-still-found
  (and (asdf:find-system "dotcl-gray" nil) t)
  t)
