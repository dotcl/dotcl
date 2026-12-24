;;; An error nothing handles in a worker thread ends that thread, not the process: ERROR, a THROW with no
;;; CATCH and an error in a function INTERRUPT-THREAD runs behave as the errors the runtime signals itself
;;; (CAR of a non-list) always did. The cleanup forms of the thread run, a handler inside the thread still
;;; takes its error, and the thread's own work that finishes is joined as before.

(require "dotcl-thread")

(defvar *tue-log* nil)

(defun %tue-wait-dead (th)
  (let ((deadline (+ (get-internal-real-time) (* 20 internal-time-units-per-second))))
    (loop while (and (dotcl-thread:thread-alive-p th) (< (get-internal-real-time) deadline))
          do (sleep 0.02))
    (dotcl-thread:thread-alive-p th)))

(deftest thread-unhandled-error.error-throw-and-cleanup
  (let ((alive '()))
    (setq *tue-log* nil)
    (push (%tue-wait-dead (dotcl-thread:make-thread (lambda () (error "plain")) :name "tue-error")) alive)
    (push (%tue-wait-dead (dotcl-thread:make-thread (lambda () (throw 'tue-no-catch 1)) :name "tue-throw")) alive)
    (push (%tue-wait-dead (dotcl-thread:make-thread (lambda () (car (identity 5))) :name "tue-car")) alive)
    (push (%tue-wait-dead (dotcl-thread:make-thread
                           (lambda () (unwind-protect (error "with cleanup") (push :cleaned *tue-log*)))
                           :name "tue-cleanup"))
          alive)
    (list (nreverse alive) *tue-log*))
  ((nil nil nil nil) (:cleaned)))

(deftest thread-unhandled-error.handled-and-normal-threads-unchanged
  (let ((a (dotcl-thread:make-thread (lambda () (handler-case (error "inside") (error () :caught))) :name "tue-handled"))
        (b (dotcl-thread:make-thread (lambda () (+ 1 2)) :name "tue-plain")))
    (list (dotcl-thread:thread-join a) (dotcl-thread:thread-join b)))
  (:caught 3))

(deftest thread-unhandled-error.process-goes-on
  (let ((th (dotcl-thread:make-thread (lambda () (sleep 5)) :name "tue-sleeper")))
    (sleep 0.1)
    (dotcl:interrupt-thread th (lambda () (error "from an interrupt")))
    (let ((dead (not (%tue-wait-dead th))))
      (list dead :still-running)))
  (t :still-running))
