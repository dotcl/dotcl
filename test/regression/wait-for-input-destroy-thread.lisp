;;; DOTCL-BSD-SOCKETS:WAIT-FOR-INPUT waits in slices that run what INTERRUPT-THREAD queued, so DESTROY-THREAD
;;; ends a thread waiting in it. Its other behaviour is unchanged: the TIMEOUT argument (NIL, 0, a fraction),
;;; the value (the readable sockets, in the order given), input that is already there, buffered stream input.

(require "dotcl-thread")
(require "dotcl-bsd-sockets")

(defun %wfi-listen ()
  (let ((s (make-instance 'dotcl-bsd-sockets:inet-socket :type :stream)))
    (dotcl-bsd-sockets:socket-bind s #(127 0 0 1) 0)
    (dotcl-bsd-sockets:socket-listen s 5)
    s))

(defun %wfi-port (s) (nth-value 1 (dotcl-bsd-sockets:socket-name s)))

(defun %wfi-pair ()
  "A listening socket, a client connected to it and the accepted socket."
  (let* ((l (%wfi-listen))
         (c (dotcl-bsd-sockets:tcp-connect "127.0.0.1" (%wfi-port l) :timeout 5))
         (a (dotcl-bsd-sockets:socket-accept l)))
    (values l c a)))

(defun %wfi-send (socket text)
  (let ((st (dotcl-bsd-sockets:socket-make-stream socket)))
    (write-string text st)
    (finish-output st)))

(defun %wfi-seconds (thunk)
  (let ((t0 (get-internal-real-time)))
    (let ((v (funcall thunk)))
      (list v (/ (- (get-internal-real-time) t0) (float internal-time-units-per-second))))))

(deftest wait-for-input-destroy-thread.thread-ends
  (let* ((s (%wfi-listen))
         (cleanup nil)
         (th (dotcl-thread:make-thread
              (lambda ()
                (unwind-protect (dotcl-bsd-sockets:wait-for-input s)
                  (setf cleanup t)))
              :name "wfi-waiter")))
    (sleep 0.3)
    (let ((before (dotcl-thread:thread-alive-p th)))
      (dotcl-thread:destroy-thread th)
      (let ((deadline (+ (get-internal-real-time) (* 30 internal-time-units-per-second))))
        (loop while (and (dotcl-thread:thread-alive-p th) (< (get-internal-real-time) deadline))
              do (sleep 0.05)))
      (let ((after (dotcl-thread:thread-alive-p th)))
        (dotcl-bsd-sockets:socket-close s)
        (list before after cleanup))))
  (t nil t))

(deftest wait-for-input-destroy-thread.timeouts
  (let ((s (%wfi-listen)))
    (unwind-protect
         (let ((zero (%wfi-seconds (lambda () (dotcl-bsd-sockets:wait-for-input s :timeout 0))))
               (frac (%wfi-seconds (lambda () (dotcl-bsd-sockets:wait-for-input s :timeout 0.25))))
               (int (%wfi-seconds (lambda () (dotcl-bsd-sockets:wait-for-input (list s) :timeout 1)))))
           (list (null (first zero)) (< (second zero) 0.2)
                 (null (first frac)) (<= 0.2 (second frac) 1.5)
                 (null (first int)) (<= 0.9 (second int) 2.5)))
      (dotcl-bsd-sockets:socket-close s)))
  (t t t t t t))

(deftest wait-for-input-destroy-thread.input-already-there
  (multiple-value-bind (l c a) (%wfi-pair)
    (unwind-protect
         (let ((idle (dotcl-bsd-sockets:wait-for-input a :timeout 0)))
           (%wfi-send c "x")
           (sleep 0.1)
           (let ((r (%wfi-seconds (lambda () (dotcl-bsd-sockets:wait-for-input a)))))
             (list idle (eq (first (first r)) a) (< (second r) 0.5))))
      (dolist (s (list l c a)) (dotcl-bsd-sockets:socket-close s))))
  (nil t t))

(deftest wait-for-input-destroy-thread.data-arrives-while-waiting
  (multiple-value-bind (l c a) (%wfi-pair)
    (unwind-protect
         (let ((th (dotcl-thread:make-thread (lambda () (sleep 0.4) (%wfi-send c "y")))))
           (let ((r (%wfi-seconds (lambda () (dotcl-bsd-sockets:wait-for-input a :timeout 5)))))
             (dotcl-thread:thread-join th)
             (list (eq (first (first r)) a) (<= 0.3 (second r) 1.5))))
      (dolist (s (list l c a)) (dotcl-bsd-sockets:socket-close s))))
  (t t))

(deftest wait-for-input-destroy-thread.several-sockets
  (multiple-value-bind (l c a) (%wfi-pair)
    (unwind-protect
         (let ((l2 (%wfi-listen)))
           (unwind-protect
                (progn
                  (%wfi-send c "z")
                  (sleep 0.1)
                  ;; A listener with a connection waiting and a socket with data are readable; an idle listener is not.
                  (let* ((c2 (dotcl-bsd-sockets:tcp-connect "127.0.0.1" (%wfi-port l2) :timeout 5))
                         (ready (dotcl-bsd-sockets:wait-for-input (list l a l2) :timeout 2)))
                    (dotcl-bsd-sockets:socket-close c2)
                    (list (length ready) (and (member a ready) t) (and (member l2 ready) t) (and (member l ready) t))))
             (dotcl-bsd-sockets:socket-close l2)))
      (dolist (s (list l c a)) (dotcl-bsd-sockets:socket-close s))))
  (2 t t nil))

(deftest wait-for-input-destroy-thread.buffered-stream-input
  (multiple-value-bind (l c a) (%wfi-pair)
    (unwind-protect
         (let ((st (dotcl-bsd-sockets:socket-make-stream a)))
           (%wfi-send c "ab")
           (sleep 0.1)
           (read-char st)
           ;; "b" is in the stream's buffer, not on the wire: the socket still counts as readable.
           (let ((r (%wfi-seconds (lambda () (dotcl-bsd-sockets:wait-for-input a :timeout 3)))))
             (list (eq (first (first r)) a) (< (second r) 0.5))))
      (dolist (s (list l c a)) (dotcl-bsd-sockets:socket-close s))))
  (t t))
