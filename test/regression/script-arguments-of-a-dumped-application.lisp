;;; An application written by DOTCL:SAVE-APPLICATION sets UIOP::*IMAGE-DUMPED-P* to :EXECUTABLE, so
;;; UIOP:COMMAND-LINE-ARGUMENTS takes everything after the first element of DOTCL:COMMAND-LINE-ARGUMENTS
;;; as the user's arguments. A fasl application started as `dotcl app.fasl a b` used to get
;;; ("--" "a" "b"): the "--" a plain script is given to be found by UIOP stayed in the list.

(defvar *sad-exe* (ignore-errors (dotnet:static "System.Environment" "ProcessPath")))
(defvar *sad-core* (regression-child-core))

(defun %sad-run (script &rest args)
  (let* ((path (merge-pathnames (format nil "dotcl-sad-~d.lisp" (dotcl:getpid))
                                (dotnet:static "System.IO.Path" "GetTempPath"))))
    (unwind-protect
         (progn
           (with-open-file (s path :direction :output :if-exists :supersede)
             (write-string script s))
           (let* ((p (dotcl:launch-process *sad-exe* (append (list "--core" *sad-core* (namestring path)) args)))
                  (out (with-output-to-string (o)
                         (loop for line = (read-line (dotcl:process-output p) nil nil)
                               while line do (write-line (string-right-trim '(#\return) line) o)))))
             (dotcl:process-wait p)
             (string-trim '(#\space #\newline) out)))
      (when (probe-file path) (delete-file path)))))

(deftest-emitting-only script-arguments-of-a-dumped-application.executable-flag
  (%sad-run "(defpackage :uiop (:use :cl)) (defvar uiop::*image-dumped-p* :executable) (prin1 (dotcl:command-line-arguments))"
            "bob" "carol")
  "(\"dotcl\" \"bob\" \"carol\")")

(deftest-emitting-only script-arguments-of-a-dumped-application.plain-script
  (%sad-run "(defpackage :uiop (:use :cl)) (defvar uiop::*image-dumped-p* nil) (prin1 (dotcl:command-line-arguments))"
            "bob" "carol")
  "(\"dotcl\" \"--\" \"bob\" \"carol\")")

(deftest-emitting-only script-arguments-of-a-dumped-application.no-uiop
  (%sad-run "(prin1 (dotcl:command-line-arguments))" "bob")
  "(\"dotcl\" \"--\" \"bob\")")
