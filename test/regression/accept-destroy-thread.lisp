;;; DESTROY-THREAD ends a thread that waits in SOCKET-ACCEPT for a connection, and the listening
;;; socket it held can then be closed and its port bound again.

(require "dotcl-thread")
(require "dotcl-bsd-sockets")

(defun %adt-listen ()
  (let ((s (make-instance 'dotcl-bsd-sockets:inet-socket :type :stream)))
    (dotcl-bsd-sockets:socket-bind s #(127 0 0 1) 0)
    (dotcl-bsd-sockets:socket-listen s 5)
    s))

(deftest accept-destroy-thread.thread-ends
  (let* ((s (%adt-listen))
         (th (dotcl-thread:make-thread
              (lambda ()
                (handler-case (dotcl-bsd-sockets:socket-accept s)
                  (error () :accept-error)))
              :name "adt-acceptor")))
    (sleep 0.3)
    (let ((before (dotcl-thread:thread-alive-p th)))
      (dotcl-thread:destroy-thread th)
      (let ((deadline (+ (get-internal-real-time) (* 30 internal-time-units-per-second))))
        (loop while (and (dotcl-thread:thread-alive-p th) (< (get-internal-real-time) deadline))
              do (sleep 0.05)))
      (let ((after (dotcl-thread:thread-alive-p th)))
        (dotcl-bsd-sockets:socket-close s)
        (list before after))))
  (t nil))

(deftest accept-destroy-thread.connection-still-accepted
  (let* ((s (%adt-listen))
         (port (nth-value 1 (dotcl-bsd-sockets:socket-name s)))
         (th (dotcl-thread:make-thread
              (lambda () (multiple-value-bind (c) (dotcl-bsd-sockets:socket-accept s)
                           (prog1 (and c t) (dotcl-bsd-sockets:socket-close c))))
              :name "adt-acceptor2")))
    (sleep 0.3)
    (let ((c (dotcl-bsd-sockets:tcp-connect "127.0.0.1" port :timeout 5)))
      (prog1 (dotcl-thread:thread-join th)
        (dotcl-bsd-sockets:socket-close c)
        (dotcl-bsd-sockets:socket-close s))))
  t)
