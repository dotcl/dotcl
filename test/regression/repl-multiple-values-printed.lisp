;;; regression: full-tier-only skip-under-interp
;;; The REPL prints every value a form returns, one per line, and nothing for (VALUES), as the REPL
;;; of every other implementation does. It used to print the first value only ((floor 7 2) showed 3)
;;; and NIL for (VALUES). / and * keep what they kept.

(require "asdf")

(defvar *rmv-exe*
  (or (ignore-errors (dotnet:static "System.Environment" "ProcessPath"))
      (error "cannot locate this process's executable")))

(defvar *rmv-dir*
  (let ((dir (concatenate 'string (regression-temp-dir) "/dotcl-repl-multiple-values-test/")))
    (ensure-directories-exist dir)
    dir))

(defun rmv-image ()
  (let* ((args (dotnet:static "System.Environment" "GetCommandLineArgs"))
         (count (dotnet:invoke args "Length")))
    (or (loop for i below (1- count)
              when (equal (dotnet:invoke args "GetValue" i) "--core")
                return (list "--core" (dotnet:invoke args "GetValue" (1+ i))))
        (list "--core" (regression-child-core)))))

(defun rmv-run (lines)
  (let ((input (concatenate 'string *rmv-dir* "input.lisp")))
    (with-open-file (out input :direction :output :if-exists :supersede)
      (dolist (line lines) (write-string line out) (terpri out)))
    (multiple-value-bind (out err code)
        (ignore-errors
         (uiop:run-program (append (list *rmv-exe*) (rmv-image) (list "--no-init" "repl"))
                           :input (pathname input) :output :string :error-output :string
                           :ignore-error-status t))
      (declare (ignore err code))
      ;; Windows ends lines with CR LF: compare on LF alone.
      (remove #\Return (or out "")))))

(defvar *rmv-out*
  (rmv-run '("(values 1 2 3)" "(floor 7 2)" "(values)" "(list 9)" "/" "*")))

(deftest repl-multiple-values-printed.every-value
  (list (and (search (format nil "CL-USER> 1~%2~%3~%") *rmv-out*) t)
        (and (search (format nil "CL-USER> 3~%1~%") *rmv-out*) t))
  (t t))

(deftest repl-multiple-values-printed.no-values-prints-nothing
  ;; after (VALUES) the next prompt follows on the same line
  (and (search "CL-USER> CL-USER> (9)" *rmv-out*) t)
  t)

(deftest repl-multiple-values-printed.history-unchanged
  (and (search "CL-USER> ((9))" *rmv-out*) t)
  t)
