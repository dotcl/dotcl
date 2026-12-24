;;; SLEEP is cut short by Ctrl+C. The console's Ctrl+C only sets a flag (ConditionSystem.RequestInterrupt)
;;; that is delivered at the next safepoint, and a SLEEP that was one blocking Thread.Sleep reached none
;;; until it ended: (sleep 60) at the REPL could not be stopped. It now sleeps in slices of 50 ms and
;;; looks at the flag after each.

(require "dotcl-thread")

(defvar *sc-done* nil)

(defun %sc-sleep-interrupted (seconds delay)
  "Run (SLEEP SECONDS) while another thread requests an interrupt every 0.1 s after DELAY seconds
   until the sleep has ended (the pending-interrupt flag is shared by all threads, so the request that
   this thread makes can be taken by the helper's own next call; it asks again). Returns the outcome
   and whether the sleep ended within 20 seconds."
  (setf *sc-done* nil)
  (let ((start (get-internal-real-time))
        (th (dotcl-thread:make-thread
             (lambda ()
               (dotnet:static "System.Threading.Thread" "Sleep" (round (* 1000 delay)))
               (loop until *sc-done*
                     do (handler-case
                            (progn (dotnet:static "DotCL.ConditionSystem" "RequestInterrupt")
                                   (dotnet:static "System.Threading.Thread" "Sleep" 100))
                          (interactive-interrupt () nil)))))))
    (let ((result (handler-case (progn (sleep seconds) :finished)
                    (interactive-interrupt () :interrupted))))
      (setf *sc-done* t)
      (loop while (dotcl-thread:thread-alive-p th) do (dotnet:static "System.Threading.Thread" "Sleep" 10))
      ;; a request made after the sleep ended is taken here and not by a later test
      (handler-case (sleep 0.2) (interactive-interrupt () nil))
      (list result (< (/ (- (get-internal-real-time) start) internal-time-units-per-second) 20)))))

;; Compiled only: the interrupt flag is shared by all threads and the interpreter checks it at every call, so
;; the helper thread takes its own request back before the sleeping thread looks (an interpreted run
;; cannot deliver it to the other thread). The console's Ctrl+C comes from a signal thread, not from Lisp.
(deftest-compiled-only sleep-ctrl-c.interrupts-a-long-sleep
  (%sc-sleep-interrupted 60 0.3)
  (:interrupted t))

(deftest sleep-ctrl-c.short-sleep-still-completes
  (let ((start (get-internal-real-time)))
    (sleep 0.12)
    (let ((ms (/ (* 1000 (- (get-internal-real-time) start)) internal-time-units-per-second)))
      (and (>= ms 100) (< ms 2000))))
  t)

(deftest sleep-ctrl-c.zero-and-fraction
  (list (sleep 0) (sleep 0.001))
  (nil nil))
