;;; Integration test: Ctrl-C (SIGINT) interrupts the dotcl REPL instead of killing it.
;;;
;;; On Unix the REPL reads raw fd 0 and avoids .NET's Unix console driver, so
;;; Console.CancelKeyPress never fires; SIGINT is delivered through a
;;; PosixSignalRegistration instead. This test starts a REPL on a real pty with
;;; contrib/dotcl-posix, starts an infinite call-heavy loop, sends SIGINT to the
;;; process, and checks that the REPL survives: the debugger's ABORT restart
;;; returns to top level and the next form is evaluated.
;;;
;;; Not part of `make test-regression` (it starts a second runtime); run it with
;;;
;;;     make test-sigint-repl
;;;
;;; or by hand, with the runtime built:
;;;
;;;     dotcl test/sigint-repl.lisp [path/to/runtime.dll]
;;;
;;; Unix only. The Windows Ctrl+C is a different mechanism and is checked there.
;;; Exit status 0 on pass, 1 on failure.

(require "dotcl-posix")

(defun runtime-dll ()
  (let ((arg (first (dotcl:script-arguments))))
    (namestring
     (or (and arg (probe-file arg))
         (probe-file (merge-pathnames "../runtime/bin/Debug/net10.0/runtime.dll" *load-truename*))
         (probe-file (merge-pathnames "../runtime/bin/Release/net10.0/runtime.dll" *load-truename*))
         (error "no runtime.dll found: build the runtime first, or give its path")))))

(defun wait-until (p pred timeout)
  "Drain the pty in short steps until PRED, given the text so far, is true or TIMEOUT seconds have passed.
   A fixed sleep is not enough on a loaded machine: the debugger build starts slowly."
  (let ((deadline (+ (get-internal-real-time) (* timeout internal-time-units-per-second))))
    (loop
      (when (funcall pred (dotcl-posix:pty-process-text p)) (return t))
      (when (>= (get-internal-real-time) deadline) (return nil))
      (dotcl-posix:pty-drain p :timeout 0.5))))

(defun run-sigint-test (dll)
  ;; --no-readline: a plain line reader, so the test can feed input over the pty
  ;; without driving the raw line editor.
  (dotcl-posix:with-pty-process
      (p (list "dotnet" dll "repl" "--no-readline")
         :environment (cons "DOTNET_GCConserveMemory=7" (dotcl:posix-environ)))
    (wait-until p (lambda (text) (search "CL-USER>" text)) 90)   ; the banner and the first prompt
    (dotcl-posix:pty-write p (format nil "(loop for i from 0 do (identity i))~%"))
    (dotcl-posix:pty-drain p :timeout 2)                ; let the loop spin
    (let ((mark (length (dotcl-posix:pty-process-text p))))
      (dotcl-posix:kill (dotcl-posix:pty-process-pid p) :int)   ; the actual Ctrl-C
      (wait-until p (lambda (text) (let ((after (subseq text mark)))
                                     (or (search "INTERACTIVE-INTERRUPT" after)
                                         (search "interrupt" after :test (function char-equal)))))
                  30)
      (dotcl-posix:pty-write p (format nil "(+ 40 2)~%"))       ; is the REPL still alive?
      (wait-until p (lambda (text) (search "42" (subseq text mark))) 30)
      (dotcl-posix:pty-write p (string (code-char 4)))          ; Ctrl-D to exit
      (dotcl-posix:pty-drain p :timeout 0.5)
      (let* ((after (subseq (dotcl-posix:pty-process-text p) mark))
             (interrupted (or (search "INTERACTIVE-INTERRUPT" after)
                              (search "interrupt" after :test #'char-equal)))
             (alive (search "42" after)))
        (write-string after)
        (format t "~%RESULT interrupted=~A repl_alive_after=~A~%" (and interrupted t) (and alive t))
        (and interrupted alive t)))))

(dotcl:quit (if (run-sigint-test (runtime-dll)) 0 1))
