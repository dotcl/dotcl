;;; LISTEN on a binary socket stream answers NIL while nothing has arrived and T once a byte has
;;; (as on SBCL). It used to answer T for every stream that cannot seek, so a select loop built
;;; on LISTEN (usocket's WAIT-FOR-INPUT through dotcl-bsd-sockets, Lem's message-waiting-p) took an
;;; idle connection for a readable one and then blocked reading it.

(require "dotcl-bsd-sockets")

(defun %slb-pair ()
  (let* ((server (dotcl-bsd-sockets:tcp-listen "127.0.0.1" 0))
         (port (nth-value 1 (dotcl-bsd-sockets:socket-name server)))
         (client (dotcl-bsd-sockets:tcp-connect "127.0.0.1" port :timeout 5))
         (accepted (dotcl-bsd-sockets:socket-accept server)))
    (setf (dotcl-bsd-sockets:sockopt-receive-timeout client) 3
          (dotcl-bsd-sockets:sockopt-receive-timeout accepted) 3)
    (values server client accepted)))

(defun %slb-run (fn)
  (multiple-value-bind (server client accepted) (%slb-pair)
    (unwind-protect
         (funcall fn (dotcl-bsd-sockets:socket-make-stream client :element-type '(unsigned-byte 8))
                  (dotcl-bsd-sockets:socket-make-stream accepted :element-type '(unsigned-byte 8))
                  client)
      (mapc #'dotcl-bsd-sockets:socket-close (list client accepted server)))))

(deftest socket-listen-binary.idle
  (%slb-run (lambda (c s sock)
              (declare (ignore c s))
              (list (listen (dotcl-bsd-sockets:socket-make-stream sock :element-type '(unsigned-byte 8)))
                    (dotcl-bsd-sockets:wait-for-input sock :timeout 0))))
  (nil nil))

(deftest socket-listen-binary.data-arrives-and-is-consumed
  (%slb-run (lambda (c s sock)
              (write-byte 65 s)
              (finish-output s)
              (sleep 0.2)
              (let ((ready (list (listen c) (and (dotcl-bsd-sockets:wait-for-input sock :timeout 0) t))))
                (list ready (read-byte c)
                      (list (listen c) (dotcl-bsd-sockets:wait-for-input sock :timeout 0))))))
  ((t t) 65 (nil nil)))

(deftest socket-listen-binary.writing-does-not-make-it-ready
  (%slb-run (lambda (c s sock)
              (declare (ignore s sock))
              (write-byte 1 c)
              (finish-output c)
              (listen c)))
  nil)

;;; The peer closing the connection (measured on SBCL 2.6.8 with usocket: the same three answers).
;;; At end of file LISTEN is NIL (CLHS), WAIT-FOR-INPUT still reports the socket as ready (so a
;;; select loop does not wait for ever on a closed connection) and READ-BYTE then answers EOF;
;;; bytes sent before the close are read first, LISTEN being T until they are all read.
(defun %slb-eof-run (fn)
  (multiple-value-bind (server client accepted) (%slb-pair)
    (unwind-protect
         (funcall fn (dotcl-bsd-sockets:socket-make-stream client :element-type '(unsigned-byte 8))
                  (dotcl-bsd-sockets:socket-make-stream accepted :element-type '(unsigned-byte 8))
                  client accepted)
      (mapc #'dotcl-bsd-sockets:socket-close (list client accepted server)))))

(deftest socket-listen-binary.peer-closed-listen-is-nil
  (%slb-eof-run (lambda (c s sock peer)
                  (declare (ignore s sock))
                  (dotcl-bsd-sockets:socket-close peer)
                  (sleep 0.3)
                  (listen c)))
  nil)

(deftest socket-listen-binary.peer-closed-is-ready-then-eof
  (%slb-eof-run (lambda (c s sock peer)
                  (declare (ignore s))
                  (dotcl-bsd-sockets:socket-close peer)
                  (sleep 0.3)
                  (list (and (dotcl-bsd-sockets:wait-for-input sock :timeout 1) t)
                        (read-byte c nil :eof))))
  (t :eof))

(deftest socket-listen-binary.data-then-close-is-read-first
  (%slb-eof-run (lambda (c s sock peer)
                  (declare (ignore sock))
                  (write-byte 66 s) (write-byte 67 s) (finish-output s)
                  (dotcl-bsd-sockets:socket-close peer)
                  (sleep 0.3)
                  (list (listen c) (read-byte c nil :eof) (listen c) (read-byte c nil :eof)
                        (listen c) (read-byte c nil :eof))))
  (t 66 t 67 nil :eof))
