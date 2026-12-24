;;; A script read from a pipe is run whole. LOAD looked at the first two bytes of the path to see whether it
;;; was a .NET image, which consumes them from a pipe: `echo '(print 1)' | dotcl /dev/stdin` and
;;; `dotcl <(echo '(print 1)')` ran a source without its first two characters, so nothing happened and the
;;; exit code was 0. Only a path that can be read twice is looked at now.

(require "asdf")

(defvar *lfp-exe*
  (or (ignore-errors (dotnet:static "System.Environment" "ProcessPath"))
      (error "cannot locate this process's executable")))

(defun lfp-image ()
  (let* ((args (dotnet:static "System.Environment" "GetCommandLineArgs"))
         (count (dotnet:invoke args "Length")))
    (or (loop for i below (1- count)
              when (equal (dotnet:invoke args "GetValue" i) "--core")
                return (list "--core" (dotnet:invoke args "GetValue" (1+ i))))
        (list "--core" (regression-child-core)))))

(defun lfp-run (path-args source)
  "Run a child dotcl on PATH-ARGS with SOURCE on its standard input (a pipe). The output, CR removed."
  (multiple-value-bind (out err code)
      (ignore-errors
       (uiop:run-program (append (list *lfp-exe*) (lfp-image) (list "--no-init") path-args)
                         :input (make-string-input-stream source) :output :string :error-output :string
                         :ignore-error-status t))
    (declare (ignore err code))
    (remove #\Return (or out ""))))

;; Windows has no /dev/stdin.
(defvar *lfp-have-dev-stdin* (and (probe-file "/dev/stdin") t))

(deftest load-from-pipe.script-path-dev-stdin
  (or (not *lfp-have-dev-stdin*)
      (and (search ":PIPE-OK" (lfp-run '("/dev/stdin") "(print :pipe-ok)")) t))
  t)

(deftest load-from-pipe.load-option-dev-stdin
  (or (not *lfp-have-dev-stdin*)
      (and (search ":PIPE-LOAD" (lfp-run '("--load" "/dev/stdin") "(print :pipe-load)")) t))
  t)

(deftest load-from-pipe.whole-first-line
  ;; the first characters are not lost: a one-character symbol name and a comment first
  (or (not *lfp-have-dev-stdin*)
      (let ((out (lfp-run '("/dev/stdin") (format nil ";; c~%(print (quote q))~%(print 7)~%"))))
        (and (search "Q" out) (search "7" out) t)))
  t)
