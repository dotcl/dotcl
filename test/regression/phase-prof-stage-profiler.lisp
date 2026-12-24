;;; regression: full-tier-only skip-under-interp
;;; DOTCL_PHASE_PROF=1 turns on the compiler's stage profiler (exclusive time per stage, by kind of
;;; form): COMPILE-FILE of two DEFUNs makes one row per stage with the number of calls, which is
;;; the same every run. With the variable unset the hooks the compiler tests are NIL, so the
;;; stages cost one test of a special variable each and allocate nothing.

(require "asdf")

(defvar *pps-exe*
  (or (ignore-errors (dotnet:static "System.Environment" "ProcessPath"))
      (error "cannot locate this process's executable")))

(defvar *pps-dir*
  (let ((dir (concatenate 'string (regression-temp-dir) "/dotcl-phase-prof-test/")))
    (ensure-directories-exist dir)
    dir))

(defun pps-image ()
  (let* ((args (dotnet:static "System.Environment" "GetCommandLineArgs"))
         (count (dotnet:invoke args "Length")))
    (or (loop for i below (1- count)
              when (equal (dotnet:invoke args "GetValue" i) "--core")
                return (list "--core" (dotnet:invoke args "GetValue" (1+ i))))
        (list "--core" (regression-child-core)))))

(defun pps-write (name &rest lines)
  (let ((path (concatenate 'string *pps-dir* name)))
    (with-open-file (out path :direction :output :if-exists :supersede)
      (dolist (line lines) (write-string line out) (terpri out)))
    path))

;;; The calls column of the row for STAGE in a printed phase report, or NIL.
(defun pps-calls (report stage)
  (let ((key (concatenate 'string "| " stage " ")))
    (with-input-from-string (in report)
      (loop for line = (read-line in nil) while line
            when (and (>= (length line) (length key)) (string= key line :end2 (length key)))
              do (let* ((bar (position #\| line :start (length key)))
                        (end (and bar (position #\| line :start (1+ bar)))))
                   (return (and bar end
                                (parse-integer (remove #\, (subseq line (1+ bar) end)) :junk-allowed t))))))))

(defun pps-run (env)
  (let ((src (pps-write "src.lisp"
                        "(defun pps-f1 (x) (let ((y (+ x 1))) (* y 2)))"
                        "(defun pps-f2 (x) (if (> x 0) (pps-f1 x) 0))"))
        (script nil))
    (setq script (pps-write "child.lisp"
                            (format nil "(compile-file ~S :output-file ~S)" src
                                    (concatenate 'string *pps-dir* "src.fasl"))
                            "(dotcl:phase-report)"))
    (dotnet:static "System.Environment" "SetEnvironmentVariable" "DOTCL_PHASE_PROF" env)
    (unwind-protect
         (multiple-value-bind (out err code)
             (ignore-errors
              (uiop:run-program (append (list *pps-exe*) (pps-image) (list "--no-init" "--load" script))
                                :output :string :error-output :string :ignore-error-status t))
           (declare (ignore err code))
           (remove #\Return (or out "")))
      (dotnet:static "System.Environment" "SetEnvironmentVariable" "DOTCL_PHASE_PROF" nil))))

(defvar *pps-on* (and (emitting-mode-p) (pps-run "1")))
(defvar *pps-off* (and (emitting-mode-p) (pps-run nil)))

(deftest-emitting-only phase-prof-stage-profiler.rows-when-on
  (list (pps-calls *pps-on* "form:defun")
        (pps-calls *pps-on* "cs:fasl-add")
        (pps-calls *pps-on* "pass:peephole")
        (pps-calls *pps-on* "pass:merge-locals"))
  (2 2 2 2))

(deftest-emitting-only phase-prof-stage-profiler.silent-when-off
  (list (and (search "form:defun" *pps-off*) t)
        (and (search "phase timers are off" *pps-off*) t))
  (nil t))

;;; This process runs without the variable: the hooks are not installed.
(deftest phase-prof-stage-profiler.hooks-nil-when-off
  (list (symbol-value (find-symbol "*PASS-TIME-FN*" "DOTCL-INTERNAL"))
        (symbol-value (find-symbol "*PHASE-TIME-FN*" "DOTCL-INTERNAL")))
  (nil nil))
