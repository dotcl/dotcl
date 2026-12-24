;;; DESTROY-THREAD called while the caller holds a lock that the destroyed thread's cleanup needs: the cleanup
;;; waits for the lock (the caller releases it after the call returns) and then runs to the end. A poke left
;;; pending for the destroyed thread must not cut that wait short and abort the cleanup half way (lparallel's
;;; kill-tasks destroys its workers with its workers lock held, and each worker's cleanup replaces the worker).

(require "dotcl-thread")

(defvar *dtlc-nil* nil)
(defun dtlc-spin () (loop until *dtlc-nil*))

(defun dtlc-run ()
  (let* ((lock (dotcl-thread:make-lock))
         (cleaned nil) (after-lock nil)
         (th (dotcl-thread:make-thread
              (lambda ()
                (unwind-protect (dtlc-spin)
                  (dotcl-thread:with-lock-held (lock)
                    (setq after-lock t))
                  (setq cleaned t)))
              :name "dtlc-victim"))
         (done nil))
    (sleep 0.2)
    (dotcl-thread:with-lock-held (lock)
      (dotcl-thread:destroy-thread th))
    (let ((deadline (+ (get-internal-real-time) (* 10 internal-time-units-per-second))))
      (loop until (or cleaned (> (get-internal-real-time) deadline)) do (sleep 0.01)))
    (setq done cleaned)
    (list done after-lock (progn (dotcl-thread:thread-join th) (dotcl-thread:thread-alive-p th)))))

(deftest destroy-thread-lock-cleanup.cleanup-runs-to-the-end
  (dtlc-run)
  (t t nil))

(deftest destroy-thread-lock-cleanup.repeated
  (loop repeat 5 always (equal (dtlc-run) '(t t nil)))
  t)

(deftest destroy-thread-lock-cleanup.returns-within-the-wait
  (let* ((lock (dotcl-thread:make-lock))
         (th (dotcl-thread:make-thread
              (lambda () (unwind-protect (dtlc-spin) (dotcl-thread:with-lock-held (lock) nil)))
              :name "dtlc-victim2"))
         (t0 nil) (elapsed nil))
    (sleep 0.2)
    (dotcl-thread:with-lock-held (lock)
      (setq t0 (get-internal-real-time))
      (dotcl-thread:destroy-thread th)
      (setq elapsed (/ (- (get-internal-real-time) t0) internal-time-units-per-second 1.0)))
    (dotcl-thread:thread-join th)
    (< elapsed 1.5))
  t)
