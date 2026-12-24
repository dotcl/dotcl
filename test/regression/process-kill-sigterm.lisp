;;; regression: skip-under-interp
;;; DOTCL:PROCESS-KILL with no signal asks the child to stop with SIGTERM, as SBCL's UIOP:TERMINATE-PROCESS
;;; does: a child dies with 143 (128 + 15), or runs its own trap and exits as it chooses. A child that
;;; ignores SIGTERM is killed (137) after a grace period. A signal of :KILL kills at once, another signal
;;; (a number or :TERM :INT :HUP :QUIT) is sent as it is. No timing is measured. Windows has no signals:
;;; there the process is killed as before.

(require "asdf")

#-windows
(defvar *pks-dir*
  (let ((d (concatenate 'string (regression-temp-dir) "/process-kill-sigterm/")))
    (ensure-directories-exist d)
    d))

#-windows
(defun pks-start (script)
  (let ((p (dotcl:launch-process "sh" (list "-c" script) :input nil :output nil)))
    (sleep 0.4)                         ; the shell has installed its trap
    p))

#-windows
(deftest process-kill-sigterm.default-is-term
  (let ((p (pks-start "sleep 30 & wait")))
    (dotcl:process-kill p)
    (dotcl:process-wait p))
  143)

#-windows
(deftest process-kill-sigterm.trap-runs
  (let* ((file (concatenate 'string *pks-dir* "trap.txt"))
         (p (progn (ignore-errors (delete-file file))
                   (pks-start (format nil "trap 'echo cleaned > ~a; exit 7' TERM; sleep 30 & wait" file)))))
    (dotcl:process-kill p)
    (list (dotcl:process-wait p)
          (with-open-file (s file :if-does-not-exist nil) (and s (read-line s)))))
  (7 "cleaned"))

#-windows
(deftest process-kill-sigterm.kill-keyword-is-immediate
  (let ((p (pks-start "trap '' TERM; sleep 30 & wait")))
    (dotcl:process-kill p :kill)
    (dotcl:process-wait p))
  137)

#-windows
(deftest process-kill-sigterm.other-signals
  (list (let ((p (pks-start "sleep 30 & wait"))) (dotcl:process-kill p :hup) (dotcl:process-wait p))
        (let ((p (pks-start "sleep 30 & wait"))) (dotcl:process-kill p 15) (dotcl:process-wait p)))
  (129 143))

#-windows
(deftest process-kill-sigterm.ignored-term-is-killed-after-grace
  ;; the child and its sleep ignore SIGTERM: they are killed once the grace period has run out
  (let ((p (pks-start "trap '' TERM; sleep 30 & wait")))
    (dotcl:process-kill p)
    (dotcl:process-wait p))
  137)

#-windows
(deftest process-kill-sigterm.uiop-terminate-process
  (let ((p (uiop:launch-program '("sleep" "30"))))
    (sleep 0.2)
    (uiop:terminate-process p)
    (uiop:wait-process p))
  143)

#-windows
(deftest process-kill-sigterm.unknown-signal
  (let ((p (pks-start "sleep 30 & wait")))
    (prog1 (handler-case (progn (dotcl:process-kill p :bogus) :no-error) (error () :error))
      (dotcl:process-kill p :kill) (dotcl:process-wait p)))
  :error)
