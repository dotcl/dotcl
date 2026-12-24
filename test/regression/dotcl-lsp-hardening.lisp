;;; dotcl-lsp against input a client has no business sending: a message that is valid JSON but
;;; not an object ended the serving thread (and, over stdio, the whole process), a huge
;;; Content-Length was allocated before it was read. A normal client has to be answered after
;;; each of them. Loopback client; every read has a receive timeout.

(require "dotcl-lsp")
(require "dotcl-bsd-sockets")

(defvar *lh-id* 0)

(defun %lh-connect (port)
  (let ((socket (dotcl-bsd-sockets:tcp-connect "127.0.0.1" port :timeout 10)))
    (setf (dotcl-bsd-sockets:sockopt-receive-timeout socket) 20)
    (dotcl-bsd-sockets:socket-make-stream socket :element-type '(unsigned-byte 8))))

(defun %lh-raw (stream string)
  (write-sequence (map 'vector #'char-code string) stream)
  (finish-output stream))

(defun %lh-frame (body)
  (format nil "Content-Length: ~D~C~C~C~C~A" (length body) #\Return #\Newline #\Return #\Newline body))

(defun %lh-initialize (stream)
  "The response to an initialize request on STREAM, :CLOSED / :ERROR when there is none."
  (let ((id (incf *lh-id*)))
    (handler-case
        (progn
          (dotcl-jsonrpc:write-message
           stream (list :obj "jsonrpc" "2.0" "id" id "method" "initialize" "params" (list :obj)))
          (loop for m = (dotcl-jsonrpc:read-message stream)
                do (unless m (return :closed))
                   (when (and (consp m) (eql (dotcl-jsonrpc:jget m "id") id)) (return m))))
      (error () :error))))

(defun %lh-answers-p (port)
  "Whether a fresh client gets its initialize answered."
  (let ((s (%lh-connect port)))
    (prog1 (let ((r (%lh-initialize s))) (and (consp r) (dotcl-jsonrpc:jget r "result") t))
      (ignore-errors (close s)))))

(defmacro %lh-with-server ((port) &body body)
  `(let* ((%srv (dotcl-lsp:start-server)) (,port (dotcl-lsp:server-port %srv)))
     (unwind-protect (progn ,@body) (ignore-errors (dotcl-lsp:stop-server %srv)))))

(deftest dotcl-lsp-hardening.non-object-bodies-do-not-kill-the-server
  (%lh-with-server (port)
    (loop for body in '("[1]" "5" "\"x\"" "true" "[]" "{}" "null"
                        "{\"id\":[1],\"method\":\"initialize\"}" "{\"id\":1,\"method\":5}"
                        "{\"method\":\"initialize\",\"id\":1,\"params\":5}")
          collect (let ((bad (%lh-connect port)))
                    (%lh-raw bad (%lh-frame body))
                    (sleep 0.1)
                    ;; one client at a time: the bad one has to let go before the next is served
                    (ignore-errors (close bad))
                    (%lh-answers-p port))))
  (t t t t t t t t t t))

;;; The same connection goes on after a non-object (it is ignored, not fatal).
(deftest dotcl-lsp-hardening.the-same-connection-goes-on
  (%lh-with-server (port)
    (let ((s (%lh-connect port)))
      (%lh-raw s (%lh-frame "[1]"))
      (%lh-raw s (%lh-frame "5"))
      (let ((r (%lh-initialize s)))
        (prog1 (and (consp r) (dotcl-jsonrpc:jget r "result") t) (ignore-errors (close s))))))
  t)

;;; serve-stream over in-memory streams (what stdio does): non-objects are ignored, the next
;;; message is served, and the exit code follows the protocol.
(deftest dotcl-lsp-hardening.serve-stream-ignores-non-objects
  (flet ((bytes (&rest frames)
           (let ((text (apply #'concatenate 'string frames)))
             (dotcl:string-to-octets text :external-format :utf-8))))
    (let* ((input (bytes (%lh-frame "[1]") (%lh-frame "5") (%lh-frame "\"x\"") (%lh-frame "true")
                         (%lh-frame "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"initialize\",\"params\":{}}")
                         (%lh-frame "{\"jsonrpc\":\"2.0\",\"id\":2,\"method\":\"shutdown\"}")
                         (%lh-frame "{\"jsonrpc\":\"2.0\",\"method\":\"exit\"}")))
           (in (dotnet:new "System.IO.MemoryStream" input))
           (out (dotnet:new "System.IO.MemoryStream")))
      (let ((code (dotcl-lsp:serve-stream (dotnet:to-stream in :binary t) (dotnet:to-stream out :binary t))))
        (list code (> (dotnet:invoke out "get_Length") 0)))))
  (0 t))

;;; Content-Length: a huge one is refused without being allocated; the limit itself is served.
(deftest dotcl-lsp-hardening.content-length-limit
  (%lh-with-server (port)
    (let ((old dotcl-jsonrpc::*default-max-length*))
      (setf dotcl-jsonrpc::*default-max-length* 4096)
      (unwind-protect
           (list
            (let ((s (%lh-connect port)))
              (%lh-raw s (format nil "Content-Length: 1000000000~C~C~C~C" #\Return #\Newline #\Return #\Newline))
              (prog1 (null (handler-case (dotcl-jsonrpc:read-message s) (error () nil)))
                (ignore-errors (close s))))
            (let* ((s (%lh-connect port))
                   (init "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"initialize\",\"params\":{}}")
                   (padded (concatenate 'string init (make-string (- 4096 (length init)) :initial-element #\Space))))
              (%lh-raw s (%lh-frame padded))
              (prog1 (let ((m (dotcl-jsonrpc:read-message s))) (and m (dotcl-jsonrpc:jget m "result") t))
                (ignore-errors (close s))))
            (let* ((s (%lh-connect port))
                   (init "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"initialize\",\"params\":{}}")
                   (padded (concatenate 'string init (make-string (- 4097 (length init)) :initial-element #\Space))))
              (%lh-raw s (%lh-frame padded))
              (prog1 (null (handler-case (dotcl-jsonrpc:read-message s) (error () nil)))
                (ignore-errors (close s))))
            (%lh-answers-p port))
        (setf dotcl-jsonrpc::*default-max-length* old))))
  (t t t t))

;;; The server serves one connection at a time, so a client that says nothing, or stops in the
;;; middle of a message, must not hold it for ever: the read times out, the connection is closed
;;; and the next client is answered (the timeouts are shortened here).
(deftest dotcl-lsp-hardening.a-silent-or-stalled-connection-is-closed
  (%lh-with-server (port)
    (let ((old-idle dotcl-lsp::*idle-timeout*) (old-message dotcl-lsp::*message-timeout*))
      (setf dotcl-lsp::*idle-timeout* 1 dotcl-lsp::*message-timeout* 1)
      (unwind-protect
           (list
            ;; connects and says nothing
            (let ((silent (%lh-connect port)))
              (prog1 (list (%lh-answers-p port)   ; waits behind the silent one until it times out
                           (null (handler-case (dotcl-jsonrpc:read-message silent) (error () nil))))
                (ignore-errors (close silent))))
            ;; announces a body and sends one byte of it
            (let ((stalled (%lh-connect port)))
              (%lh-raw stalled (format nil "Content-Length: 100~C~C~C~C{" #\Return #\Newline #\Return #\Newline))
              (prog1 (list (%lh-answers-p port)
                           (null (handler-case (dotcl-jsonrpc:read-message stalled) (error () nil))))
                (ignore-errors (close stalled)))))
        (setf dotcl-lsp::*idle-timeout* old-idle dotcl-lsp::*message-timeout* old-message))))
  ((t t) (t t)))

;;; Header limits (a header line without end, too many header lines) end the connection.
(deftest dotcl-lsp-hardening.header-limits
  (%lh-with-server (port)
    (list
     (let ((s (%lh-connect port)))
       (%lh-raw s (make-string 20000 :initial-element #\a))
       (prog1 (null (handler-case (dotcl-jsonrpc:read-message s) (error () nil))) (ignore-errors (close s))))
     (let ((s (%lh-connect port)))
       (%lh-raw s (with-output-to-string (o)
                    (dotimes (i 100) (format o "X-~D: y~C~C" i #\Return #\Newline))))
       (prog1 (null (handler-case (dotcl-jsonrpc:read-message s) (error () nil))) (ignore-errors (close s))))
     (%lh-answers-p port)))
  (t t t))
