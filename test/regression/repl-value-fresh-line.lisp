;;; regression: full-tier-only skip-under-interp
;;; The REPL starts the value of a form on a fresh line: output the form wrote that does not end in a newline
;;; ((princ "abc")) is not run into the value ("abc" used to print as abc"abc"), and after (VALUES) the next
;;; prompt starts a new line. A form with no output adds no blank line.

(require "asdf")

(defvar *rfl-exe*
  (or (ignore-errors (dotnet:static "System.Environment" "ProcessPath"))
      (error "cannot locate this process's executable")))

(defvar *rfl-dir*
  (let ((dir (concatenate 'string (regression-temp-dir) "/dotcl-repl-fresh-line-test/")))
    (ensure-directories-exist dir)
    dir))

(defun rfl-image ()
  (let* ((args (dotnet:static "System.Environment" "GetCommandLineArgs"))
         (count (dotnet:invoke args "Length")))
    (or (loop for i below (1- count)
              when (equal (dotnet:invoke args "GetValue" i) "--core")
                return (list "--core" (dotnet:invoke args "GetValue" (1+ i))))
        (list "--core" (regression-child-core)))))

(defun rfl-run (lines)
  (let ((input (concatenate 'string *rfl-dir* "input.lisp")))
    (with-open-file (out input :direction :output :if-exists :supersede)
      (dolist (line lines) (write-string line out) (terpri out)))
    (multiple-value-bind (out err code)
        (ignore-errors
         (uiop:run-program (append (list *rfl-exe*) (rfl-image) (list "--no-init" "repl"))
                           :input (pathname input) :output :string :error-output :string
                           :ignore-error-status t))
      (declare (ignore err code))
      ;; Windows ends lines with CR LF: compare on LF alone.
      (remove #\Return (or out "")))))

(defvar *rfl-out*
  (rfl-run '("(princ \"abc\")" "(progn (princ \"xy\") 5)" "(progn (princ \"q\") (values))" "(print 7)" "(+ 1 2)")))

(deftest repl-value-fresh-line.output-then-value
  ;; output that does not end in a newline is not run into the value
  (list (and (search (format nil "CL-USER> abc~%\"abc\"~%") *rfl-out*) t)
        (and (search (format nil "CL-USER> xy~%5~%") *rfl-out*) t))
  (t t))

(deftest repl-value-fresh-line.no-value-and-no-output
  ;; after (VALUES) with output the prompt starts a new line; a form with no output adds no blank line
  (list (and (search (format nil "CL-USER> q~%CL-USER> ") *rfl-out*) t)
        (and (search (format nil "CL-USER> 3~%") *rfl-out*) t)
        (null (search (format nil "~%~%CL-USER> 3") *rfl-out*)))
  (t t t))
