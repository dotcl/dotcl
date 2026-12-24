;;; Setting a receive timeout on an accepted connection whose peer has already reset it must not
;;; signal: BSD kernels answer setsockopt on such a socket with EINVAL, and a server setting the
;;; timeouts of each new connection in its accept loop would die of one reset client. The reset is
;;; reported by the first read on that connection instead. The peer may have sent part of a request
;;; before resetting, so the socket can still hold unread data.

(require "dotcl-bsd-sockets")

(deftest socket-timeout-reset-peer.accepted-sockets-take-a-timeout
  (let* ((server (dotcl-bsd-sockets:tcp-listen "127.0.0.1" 0 :backlog 50))
         (port (nth-value 1 (dotcl-bsd-sockets:socket-name server)))
         (accepted 0) (failed 0))
    (dotimes (k 20)
      (let ((c (dotcl-bsd-sockets:tcp-connect "127.0.0.1" port :timeout 5)))
        (ignore-errors
         (let ((bytes (map (quote (vector (unsigned-byte 8))) (function char-code) "GET /hel")))
           (dotcl-bsd-sockets:socket-send c bytes (length bytes))))
        (ignore-errors
         (dotnet:invoke (dotcl-bsd-sockets::socket-handle c) "set_LingerState"
                        (dotnet:new "System.Net.Sockets.LingerOption" t 0)))
        (dotcl-bsd-sockets:socket-close c)))
    (dotimes (k 20)
      (let ((a (handler-case (dotcl-bsd-sockets:socket-accept server) (error () nil))))
        (when a
          (incf accepted)
          (handler-case (setf (dotcl-bsd-sockets:sockopt-receive-timeout a) 20)
            (error () (incf failed)))
          (dotcl-bsd-sockets:socket-close a))))
    (dotcl-bsd-sockets:socket-close server)
    (list (plusp accepted) failed))
  (t 0))
