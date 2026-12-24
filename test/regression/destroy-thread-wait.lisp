;;; DESTROY-THREAD returns once the thread has unwound (a bounded wait), so a caller that destroys a server
;;; thread and starts the next one at once finds what the thread held (its listening socket) released.

(require "dotcl-thread")
(require "dotcl-bsd-sockets")

(deftest destroy-thread-wait.accepting-thread-is-gone-on-return
  (let* ((s (let ((sock (make-instance 'dotcl-bsd-sockets:inet-socket :type :stream)))
              (dotcl-bsd-sockets:socket-bind sock #(127 0 0 1) 0)
              (dotcl-bsd-sockets:socket-listen sock 5)
              sock))
         (th (dotcl-thread:make-thread
              (lambda () (unwind-protect (handler-case (dotcl-bsd-sockets:socket-accept s) (error () :err))
                           (dotcl-bsd-sockets:socket-close s)))
              :name "dtw-acceptor")))
    (sleep 0.3)
    (dotcl-thread:destroy-thread th)
    (not (dotcl-thread:thread-alive-p th)))
  t)

(deftest destroy-thread-wait.sleeping-thread-is-gone-on-return
  (let ((th (dotcl-thread:make-thread (lambda () (sleep 30)) :name "dtw-sleeper")))
    (sleep 0.2)
    (dotcl-thread:destroy-thread th)
    (not (dotcl-thread:thread-alive-p th)))
  t)

(deftest destroy-thread-wait.the-wait-is-bounded
  ;; A thread that cannot be interrupted (WITHOUT-INTERRUPTS) outlives the destroy: the call still returns.
  (let* ((go nil)
         (th (dotcl-thread:make-thread
              (lambda () (dotcl:without-interrupts (loop until go do (sleep 0.01))))
              :name "dtw-stubborn"))
         (t0 (get-internal-real-time)))
    (sleep 0.2)
    (dotcl-thread:destroy-thread th)
    (let ((elapsed (/ (- (get-internal-real-time) t0) internal-time-units-per-second 1.0)))
      (setq go t)
      (dotcl-thread:thread-join th)
      (< elapsed 3.0)))
  t)

(deftest destroy-thread-wait.a-thread-can-destroy-itself
  (let ((th (dotcl-thread:make-thread (lambda () (dotcl-thread:destroy-thread (dotcl:current-thread)) :after)
                                      :name "dtw-self")))
    (handler-case (progn (dotcl-thread:thread-join th) t) (error () t)))
  t)

;;; A destroy (or an INTERRUPT-THREAD) that reaches a thread as it ends is never drained by that thread. Each queued request
;;; raised the process-wide count of requests waiting at a safepoint, and a count that stays above zero keeps every loop poll
;;; in the process on its slow path -- where a loop with a live double allocates on x64 Unix (32 bytes an iteration).
(defun %dtw-field (type name)
  (dotnet:invoke (dotnet:invoke (dotnet:static "System.Type" "GetType" type) "GetField" name 40) "GetValue" nil))

(defun %dtw-double-loop-bytes ()
  (flet ((run () (let ((x 0d0)) (declare (type double-float x)) (dotimes (i 100000) (incf x 1d0)) x)))
    (run)
    (min-allocated-bytes (function run) 3)))

(deftest destroy-thread-wait.requests-for-ended-threads-are-taken-back
  (let ((before (%dtw-field "DotCL.Runtime, DotCL.Runtime" "SafepointInterruptsPending")))
    (dotimes (k 400)
      (let ((th (dotcl-thread:make-thread (lambda () (let ((x 0)) (dotimes (i (* 40 (mod k 7))) (incf x))) :done)
                                          :name "dtw-race")))
        (dotcl-thread:destroy-thread th)))
    (sleep 0.5)
    (= before (%dtw-field "DotCL.Runtime, DotCL.Runtime" "SafepointInterruptsPending")))
  t)

(deftest-compiled-only destroy-thread-wait.a-loop-after-the-destroys-allocates-nothing
  (progn
    (dotimes (k 200)
      (dotcl-thread:destroy-thread (dotcl-thread:make-thread (lambda () (sleep 0.0005) :done) :name "dtw-loop")))
    (sleep 0.3)
    (< (%dtw-double-loop-bytes) 100000))
  t)
