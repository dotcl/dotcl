;;; The DAP server before authentication: a client that has not proven anything must not be able
;;; to kill the server (a message that is valid JSON but not an object), to allocate memory on a
;;; whim (a huge Content-Length), or to cut the attached editor off (a second connection).
;;; Everything here is a loopback client against a server in this process.

(require "dotcl-dap")
(require "dotcl-bsd-sockets")

(defvar *dh-token* "hardening-token-0123456789")
(defvar *dh-seq* 0)

(defun %dh-connect (port)
  (let ((socket (dotcl-bsd-sockets:tcp-connect "127.0.0.1" port :timeout 10)))
    (setf (dotcl-bsd-sockets:sockopt-receive-timeout socket) 20)
    (dotcl-bsd-sockets:socket-make-stream socket :element-type '(unsigned-byte 8))))

(defun %dh-raw (stream string)
  (write-sequence (map 'vector #'char-code string) stream)
  (finish-output stream))

(defun %dh-frame (body)
  (format nil "Content-Length: ~D~C~C~C~C~A" (length body) #\Return #\Newline #\Return #\Newline body))

(defun %dh-disconnect-p (condition)
  "True when CONDITION is the connection having been closed by the peer: end of file, or a
reset / broken pipe / abort / closed socket error. A platform reports the same close either way
(Windows raises on the write that follows the peer's close), so both mean the server hung up."
  (or (typep condition 'end-of-file)
      (let ((text (string-downcase (princ-to-string condition))))
        (and (some (lambda (word) (search word text))
                   '("reset" "broken pipe" "aborted" "forcibly closed" "closed" "eof" "end of file"))
             t))))

(defun %dh-request (stream command &rest args)
  "The response to COMMAND, :CLOSED when the connection ended (as an end of file or as a
disconnect error), :ERROR on any other failure."
  (let ((seq (incf *dh-seq*)))
    (handler-case
        (progn
          (dotcl-dap::write-message
           stream (list :obj "seq" seq "type" "request" "command" command "arguments" (cons :obj args)))
          (loop for m = (dotcl-dap::read-message stream)
                do (unless m (return :closed))
                   (when (and (equal (dotcl-dap::jget m "type") "response")
                              (eql (dotcl-dap::jget m "request_seq") seq))
                     (return m))))
      (error (e) (if (%dh-disconnect-p e) :closed :error)))))

(defun %dh-ok (response)
  (and (consp response) (eq (dotcl-dap::jget response "success") t)))

(defun %dh-attach (port)
  "A new client that initializes and attaches with the right token: its stream, or NIL."
  (let ((s (%dh-connect port)))
    (and (%dh-ok (%dh-request s "initialize" "adapterID" "dotcl"))
         (%dh-ok (%dh-request s "attach" "token" *dh-token*))
         s)))

(defmacro %dh-with-server ((port) &body body)
  `(let* ((%srv (dotcl-dap:start-server :token *dh-token*))
          (,port (dotcl-dap:server-port %srv)))
     (unwind-protect (progn ,@body)
       (ignore-errors (dotcl-dap:stop-server %srv)))))


;;; A. A message that is valid JSON and not an object ends that connection, not the server.
(deftest dotcl-dap-hardening.non-object-bodies-do-not-kill-the-server
  (%dh-with-server (port)
    (loop for body in '("[1]" "5" "null" "\"x\"" "true" "[]" "[{\"command\":\"initialize\"}]"
                        "{\"command\":5}" "{\"command\":null,\"seq\":1}" "{\"seq\":\"x\",\"type\":7}")
          collect (let ((bad (%dh-connect port)))
                    (%dh-raw bad (%dh-frame body))
                    (sleep 0.1)
                    (let ((again (%dh-attach port)))
                      (prog1 (and again (%dh-ok (%dh-request again "threads")) t)
                        (ignore-errors (close bad))
                        (when again (ignore-errors (close again))))))))
  (t t t t t t t t t t))

;;; E. Content-Length has a limit: above it the connection is closed without reading the body.
(deftest dotcl-dap-hardening.content-length-limit
  (%dh-with-server (port)
    (let ((old dotcl-dap::*max-message-length*)
          (initialize "{\"seq\":1,\"type\":\"request\",\"command\":\"initialize\"}"))
      (setf dotcl-dap::*max-message-length* 4096)
      (unwind-protect
           (list
            ;; 1e9 announced: closed, and the server answers the next client
            (let ((s (%dh-connect port)))
              (%dh-raw s (format nil "Content-Length: 1000000000~C~C~C~C" #\Return #\Newline #\Return #\Newline))
              (prog1 (eq (%dh-request s "initialize") :closed) (ignore-errors (close s))))
            ;; exactly at the limit (padded with spaces): served
            (let ((s (%dh-connect port))
                  (padded (concatenate 'string initialize
                                       (make-string (- 4096 (length initialize)) :initial-element #\Space))))
              (%dh-raw s (%dh-frame padded))
              (prog1 (let ((m (dotcl-dap::read-message s))) (and m (equal (dotcl-dap::jget m "type") "response") t))
                (ignore-errors (close s))))
            ;; one byte over: closed
            (let ((s (%dh-connect port))
                  (padded (concatenate 'string initialize
                                       (make-string (- 4097 (length initialize)) :initial-element #\Space))))
              (%dh-raw s (%dh-frame padded))
              (prog1 (null (handler-case (dotcl-dap::read-message s) (error () nil)))
                (ignore-errors (close s))))
            ;; and the server is alive
            (let ((s (%dh-attach port))) (prog1 (and s t) (when s (ignore-errors (close s))))))
        (setf dotcl-dap::*max-message-length* old))))
  (t t t t))

;;; C. A connection that has not authenticated does not cut off the attached session.
(deftest dotcl-dap-hardening.unauthenticated-connection-keeps-the-attached-session
  (%dh-with-server (port)
    (let ((editor (%dh-attach port)))
      (list
       (and editor t)
       ;; silent connection, one that only initializes, one with a wrong token, one with garbage
       (let ((silent (%dh-connect port))
             (init (%dh-connect port)))
         (%dh-raw init (%dh-frame "{\"seq\":1,\"type\":\"request\",\"command\":\"initialize\"}"))
         (let ((wrong (%dh-connect port)))
           (%dh-raw wrong (%dh-frame "{\"seq\":1,\"type\":\"request\",\"command\":\"attach\",\"arguments\":{\"token\":\"not-the-token-not-the-token\"}}"))
           (let ((junk (%dh-connect port)))
             (%dh-raw junk (%dh-frame "[1]"))
             (sleep 0.3)
             (prog1 (%dh-ok (%dh-request editor "threads"))
               (dolist (c (list silent init wrong junk)) (ignore-errors (close c)))))))
       ;; the right token does replace it, and the new client works
       (let ((newer (%dh-attach port)))
         (sleep 0.3)
         (list (and newer (%dh-ok (%dh-request newer "threads")) t)
               (not (%dh-ok (%dh-request editor "threads"))))))))
  (t t (t t)))

;;; Without a token the old rule stays: a new connection replaces the attached one.
(deftest dotcl-dap-hardening.no-token-new-connection-replaces
  (let* ((srv (dotcl-dap:start-server))
         (port (dotcl-dap:server-port srv)))
    (unwind-protect
         (let ((a (%dh-connect port)))
           (%dh-request a "initialize" "adapterID" "x")
           (%dh-request a "attach")
           (let ((b (%dh-connect port)))
             (%dh-request b "initialize" "adapterID" "x")
             (list (%dh-ok (%dh-request b "attach"))
                   (not (%dh-ok (%dh-request a "threads"))))))
      (ignore-errors (dotcl-dap:stop-server srv))))
  (t t))

;;; C, continued. A connection that arrives while a session is attached gets its initialize
;;; answered (a client that waits for the answer before it attaches works), and a wrong token is
;;; refused at attach with the attached session alive; nothing but initialize is handled before.
(deftest dotcl-dap-hardening.second-client-is-answered-before-it-attaches
  (%dh-with-server (port)
    (let ((editor (%dh-attach port)))
      (list
       ;; a wrong token: the initialize is answered, the attach is refused, the editor lives
       (let ((wrong (%dh-connect port)))
         (list (%dh-ok (%dh-request wrong "initialize" "adapterID" "x"))
               (not (%dh-ok (%dh-request wrong "attach" "token" "not-the-token-not-the-token")))
               (%dh-ok (%dh-request editor "threads"))))
       ;; dotcl/eval before attaching is refused and does not run
       (let ((early (%dh-connect port)))
         (setf (symbol-value 'cl-user::*dh-pwned*) nil)
         (%dh-request early "initialize" "adapterID" "x")
         (list (not (%dh-ok (%dh-request early "dotcl/eval" "text" "(setq cl-user::*dh-pwned* t)")))
               (progn (sleep 0.2) (symbol-value 'cl-user::*dh-pwned*))
               (%dh-ok (%dh-request editor "threads"))))
       ;; the right token: initialize answered, attach replaces the editor, eval then works
       (let ((newer (%dh-connect port)))
         (list (%dh-ok (%dh-request newer "initialize" "adapterID" "x"))
               (%dh-ok (%dh-request newer "attach" "token" *dh-token*))
               (%dh-ok (%dh-request newer "threads"))
               (not (%dh-ok (%dh-request editor "threads"))))))))
  ((t t t) (t nil t) (t t t t)))

;;; A flood of connections that never authenticate, and then a correct client.
(deftest dotcl-dap-hardening.a-flood-does-not-lock-out-the-next-client
  (%dh-with-server (port)
    (let ((editor (%dh-attach port))
          (flood (loop repeat 30 for c = (ignore-errors (%dh-connect port)) do (sleep 0.01) when c collect c)))
      (loop for c in flood for i from 0
            do (when (evenp i) (ignore-errors (%dh-raw c (%dh-frame "{\"seq\":1,\"type\":\"request\",\"command\":\"initialize\"}")))))
      (sleep 0.3)
      (let ((next (%dh-connect port)))
        (prog1 (list (%dh-ok (%dh-request editor "threads"))
                     (%dh-ok (%dh-request next "initialize" "adapterID" "x"))
                     (%dh-ok (%dh-request next "attach" "token" *dh-token*))
                     (%dh-ok (%dh-request next "threads")))
          (dolist (c flood) (ignore-errors (close c)))))))
  (t t t t))

;;; A connection that stays silent in the gate is closed after *GATE-TIMEOUT* seconds, and the
;;; attached session is untouched.
(deftest dotcl-dap-hardening.a-silent-connection-is-closed-by-the-gate
  (%dh-with-server (port)
    (let ((old dotcl-dap::*gate-timeout*)
          (editor (%dh-attach port)))
      (setf dotcl-dap::*gate-timeout* 1)
      (unwind-protect
           (let ((silent (%dh-connect port)))
             (list (null (handler-case (dotcl-dap::read-message silent) (error () nil)))
                   (%dh-ok (%dh-request editor "threads"))))
        (setf dotcl-dap::*gate-timeout* old))))
  (t t))
