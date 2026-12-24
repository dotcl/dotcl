;;; DOTCL-DAP:JACK-IN as an editor uses it: a child dotcl is started with the
;;; token, the port file and the systems in its environment and loads
;;; jack-in-lite.lisp; the test finds the port in the file, attaches with the
;;; token over loopback, runs code through dotcl/eval and dotcl/loadFile, stops
;;; at a function breakpoint, and ends the child by closing its standard input.
;;; Every read has a timeout so that a failure does not hang the suite.

(require "dotcl-dap")
(require "dotcl-bsd-sockets")

(defvar *jki-exe* (or (ignore-errors (dotnet:static "System.Environment" "ProcessPath"))
                      (error "cannot locate this process's executable")))
(defvar *jki-core* (regression-child-core))
(defvar *jki-seq* 0)

(defun %jki-lite ()
  (namestring (truename "contrib/dotcl-dap/jack-in-lite.lisp")))

(defvar *jki-child* nil "The child of the scenario, for the report of a failure.")

(defun %jki-start (env-extra)
  (setf *jki-child*
  (dotcl:launch-process *jki-exe*
                        (list "--core" *jki-core* "--load" (%jki-lite) "repl")
                        :environment (append (dotcl:posix-environ) env-extra))))

(defun %jki-port (file &optional (seconds 120))
  (loop repeat (* seconds 10)
        do (let ((text (ignore-errors
                        (with-open-file (in file) (read-line in nil "")))))
             (when (and text (plusp (length text)))
               (return (parse-integer text))))
           (sleep 0.1)))

(defvar *jki-stash* nil
  "Responses that arrived while another response was awaited (a request that waits for something,
like the evaluation stopped at a breakpoint, can be answered before the request that resumes it).")

(defun %jki-await (stream seq)
  "The response to request SEQ: from the stash if it already arrived, else read; other responses
that arrive meanwhile are stashed."
  (let ((stashed (find seq *jki-stash* :key (lambda (m) (dotcl-dap::jget m "request_seq")))))
    (if stashed
        (progn (setf *jki-stash* (remove stashed *jki-stash*)) stashed)
        (loop for m = (dotcl-dap::read-message stream)
              do (unless m (error "connection closed"))
                 (when (equal (dotcl-dap::jget m "type") "response")
                   (if (eql (dotcl-dap::jget m "request_seq") seq)
                       (return m)
                       (push m *jki-stash*)))))))

(defun %jki-request (stream command &rest args)
  (let ((seq (incf *jki-seq*)))
    (dotcl-dap::write-message
     stream (list :obj "seq" seq "type" "request" "command" command
                  "arguments" (cons :obj args)))
    (%jki-await stream seq)))

(defun %jki-connect (port)
  (let ((socket (dotcl-bsd-sockets:tcp-connect "127.0.0.1" port :timeout 10)))
    (setf (dotcl-bsd-sockets:sockopt-receive-timeout socket) 90)
    (dotcl-bsd-sockets:socket-make-stream socket :element-type '(unsigned-byte 8))))

(defun %jki-ok (m) (eq (dotcl-dap::jget m "success") t))

(defun %jki-scenario ()
  (let* ((dir (merge-pathnames "jki/" (regression-temp-dir/)))
         (port-file (namestring (merge-pathnames "port" dir)))
         (asd (merge-pathnames "jki-demo.asd" dir))
         (src (merge-pathnames "jki-demo.lisp" dir))
         (loadme (merge-pathnames "jki-loadme.lisp" dir))
         (child nil) (out '()))
    (ensure-directories-exist dir)
    (with-open-file (f port-file :direction :output :if-exists :supersede) (declare (ignore f)))
    (with-open-file (f asd :direction :output :if-exists :supersede)
      (format f "(defsystem \"jki-demo\" :components ((:file \"jki-demo\")))~%"))
    (with-open-file (f src :direction :output :if-exists :supersede)
      (format f "(defpackage :jki-demo (:use :cl))~%(in-package :jki-demo)~%(defun jki-target (x) (* x 2))~%(defvar *jki-loaded* t)~%"))
    (with-open-file (f loadme :direction :output :if-exists :supersede)
      (format f "(defvar cl-user::*jki-file-loaded* :yes)~%"))
    (flet ((note (k v) (push (cons k v) out)))
      (unwind-protect
           (progn
             (setf child (%jki-start (list "DOTCL_DAP_TOKEN=jki-token-0123456789"
                                           (format nil "DOTCL_DAP_PORT_FILE=~A" port-file)
                                           (format nil "DOTCL_DAP_PROJECT=~A" (namestring dir))
                                           (format nil "DOTCL_DAP_SYSTEMS=jki-demo~%jki-no-such-system")
                                           "DOTCL_DAP_WAIT=1")))
             (let ((port (%jki-port port-file)))
               (note :port-written (integerp port))
               ;; Every step has its own error handler: a failure is noted under its step name
               ;; instead of turning the whole scenario into one error.
               (macrolet ((step (name &body body)
                            `(handler-case (progn ,@body)
                               (error (e)
                                 (note ,name (list :step-error (princ-to-string e)))))))
                 ;; wrong token: refused
                 (step :wrong-token
                   (let ((s (%jki-connect port)))
                     (%jki-request s "initialize" "adapterID" "dotcl")
                     (note :wrong-token (%jki-ok (%jki-request s "attach" "token" "bad")))
                     (ignore-errors (close s))))
                 (let ((s (%jki-connect port)))
                   (step :attach
                     (%jki-request s "initialize" "adapterID" "dotcl")
                     (note :attach (%jki-ok (%jki-request s "attach" "token" "jki-token-0123456789"))))
                   ;; The system named in the environment is loaded once the client attached. Wait
                   ;; until JACK-IN says it has finished with the system (*JACK-IN-FINISHED*), not only
                   ;; until the function exists: the breakpoint below must not be set while the load
                   ;; is still defining it (ASDF's COMPONENT-LOADED-P stays NIL in the emit-free build).
                   (step :system-loaded
                     (let ((r nil))
                       (loop repeat 1800
                             do (setf r (%jki-request s "dotcl/eval" "text" "(and (member \"jki-demo\" dotcl-dap::*jack-in-finished* :test (function string=)) t)"))
                                (when (equal "T" (dotcl-dap::jget (dotcl-dap::jget r "body") "result"))
                                  (return))
                                (sleep 0.1))
                       (note :system-loaded
                             (equal "T" (dotcl-dap::jget (dotcl-dap::jget r "body") "result")))))
                   (step :eval
                     (let ((r (%jki-request s "dotcl/eval" "text" "(jki-demo::jki-target 21)")))
                       (note :eval (list (%jki-ok r)
                                         (dotcl-dap::jget (dotcl-dap::jget r "body") "result")))))
                   (step :load
                     (let ((r (%jki-request s "dotcl/loadFile" "path" (namestring loadme))))
                       (note :load (%jki-ok r)))
                     (let ((r (%jki-request s "dotcl/eval" "text" "cl-user::*jki-file-loaded*")))
                       (note :load-effect (dotcl-dap::jget (dotcl-dap::jget r "body") "result"))))
                   ;; a function breakpoint stops only the thread of the request; continue ends it
                   (step :breakpoint
                     (let ((r (%jki-request s "setFunctionBreakpoints"
                                            "breakpoints" (vector (list :obj "name" "jki-demo::jki-target")))))
                       (note :breakpoint
                             (map 'list (lambda (b) (dotcl-dap::jget b "verified"))
                                  (dotcl-dap::jget (dotcl-dap::jget r "body") "breakpoints")))))
                   (step :stop
                     (let ((seq (incf *jki-seq*)) (stopped nil) (answer nil))
                       (dotcl-dap::write-message
                        s (list :obj "seq" seq "type" "request" "command" "dotcl/eval"
                                "arguments" (list :obj "text" "(jki-demo::jki-target 4)")))
                       (loop for m = (dotcl-dap::read-message s)
                             do (unless m (error "connection closed"))
                                (when (equal (dotcl-dap::jget m "type") "response")
                                  (push m *jki-stash*))
                                (when (equal (dotcl-dap::jget m "event") "stopped")
                                  (setf stopped (dotcl-dap::jget (dotcl-dap::jget m "body") "threadId"))
                                  (return)))
                       (note :stopped (and stopped t))
                       (note :repl-still-answers
                             (equal "3" (dotcl-dap::jget (dotcl-dap::jget
                                                          (%jki-request s "dotcl/eval" "text" "(+ 1 2)")
                                                          "body") "result")))
                       (%jki-request s "continue" "threadId" stopped)
                       (setf answer (dotcl-dap::jget (dotcl-dap::jget (%jki-await s seq) "body") "result"))
                       (note :after-continue answer)))
                   (step :disconnect
                     (%jki-request s "disconnect")
                     (ignore-errors (close s))))))
             (close (dotcl:process-input child))
             (note :exit (let ((code (dotcl:process-wait child))) (eql code 0))))
        (when (and child (ignore-errors (dotcl:process-alive-p child)))
          (ignore-errors (close (dotcl:process-input child)))
          (ignore-errors (dotcl:process-kill child)))
        (ignore-errors (delete-file port-file))
        (ignore-errors (delete-file asd))
        (ignore-errors (delete-file src))
        (ignore-errors (delete-file loadme))))
    (nreverse out)))

(defun %jki-child-report ()
  "What the child printed, for the message of a failed scenario."
  (let ((child *jki-child*))
    (if (null child)
        "no child"
        (progn
          (ignore-errors (close (dotcl:process-input child)))
          (sleep 1)
          (when (ignore-errors (dotcl:process-alive-p child)) (ignore-errors (dotcl:process-kill child)))
          (with-output-to-string (o)
            (dolist (stream (list (dotcl:process-output child) (dotcl:process-error child)))
              (ignore-errors
               (loop for line = (read-line stream nil nil) while line do (write-line line o)))))))))

(defmacro %jki-scenario-deftest (&rest body)
  "A test of the child-process scenario. Under :INTERPRET the suite runs as `dotnet runtime.dll', so
the executable of this process is the dotnet host and cannot start a child from --core; the compiled and
emit-free runs cover the scenario."
  `(unless (interpret-mode-p) (deftest ,@body)))

(defvar *jki-result*
  (if (interpret-mode-p)
      nil
      (handler-case (%jki-scenario)
        (error (e)
          (list (cons :error (format nil "~A; child said: ~A"
                                     (princ-to-string e) (%jki-child-report)))))))
  "What the scenario saw, as an alist; NIL under :INTERPRET (see %JKI-SCENARIO-DEFTEST).")

(defun %jki-get (&rest keys)
  (mapcar (lambda (k) (cdr (assoc k *jki-result*))) keys))

(%jki-scenario-deftest dotcl-dap-jack-in.no-scenario-error
  ;; the scenario error, and every step that failed with the message of its error
  (remove nil (mapcar (lambda (cell)
                        (and (or (eq (car cell) :error)
                                 (and (consp (cdr cell)) (eq (cadr cell) :step-error)))
                             cell))
                      *jki-result*))
  nil)

(%jki-scenario-deftest dotcl-dap-jack-in.port-file
  (%jki-get :port-written)
  (t))

(%jki-scenario-deftest dotcl-dap-jack-in.wrong-token-refused
  (%jki-get :wrong-token)
  (nil))

(%jki-scenario-deftest dotcl-dap-jack-in.attach-and-eval
  (%jki-get :attach :eval)
  (t (t "42")))

(%jki-scenario-deftest dotcl-dap-jack-in.systems-loaded-after-attach
  (%jki-get :system-loaded)
  (t))

(%jki-scenario-deftest dotcl-dap-jack-in.breakpoint-stops-only-the-request-thread
  (%jki-get :breakpoint :stopped :repl-still-answers :after-continue)
  ((t) t t "8"))

(%jki-scenario-deftest dotcl-dap-jack-in.missing-system-does-not-stop-the-server
  (%jki-get :eval)
  ((t "42")))

(%jki-scenario-deftest dotcl-dap-jack-in.load-file
  (%jki-get :load :load-effect)
  (t ":YES"))

(%jki-scenario-deftest dotcl-dap-jack-in.child-exits-when-stdin-closes
  (%jki-get :exit)
  (t))

;;; The port file is only written when it is a plain file.
(deftest dotcl-dap-jack-in.port-file-symlink-refused
  (let* ((dir (merge-pathnames "jki-link/" (regression-temp-dir/)))
         (target (merge-pathnames "target" dir))
         (link (merge-pathnames "link" dir)))
    (ensure-directories-exist dir)
    (with-open-file (f target :direction :output :if-exists :supersede) (declare (ignore f)))
    (ignore-errors (delete-file link))
    (if (not (ignore-errors (dotnet:static "System.IO.File" "CreateSymbolicLink" (namestring link) (namestring target)) t))
        ;; A runner that may not create symbolic links (Windows without the privilege) cannot test this.
        :refused
        (unwind-protect
             (handler-case (progn (dotcl-dap::%write-port-file (namestring link) 1) :written)
               (error () :refused))
          (ignore-errors (delete-file link))
          (ignore-errors (delete-file target)))))
  :refused)

(deftest dotcl-dap-jack-in.port-file-must-exist
  (handler-case (progn (dotcl-dap::%write-port-file
                        (namestring (merge-pathnames "no-such-port-file" (regression-temp-dir/))) 1)
                       :written)
    (error () :refused))
  :refused)

(deftest dotcl-dap-jack-in.directory-names
  (list (dotcl-dap::uiop-dir "a") (dotcl-dap::uiop-dir "b/"))
  ("a/" "b/"))

;;; JACK-IN refuses to start a server without a token of at least 16 characters, takes the token
;;; out of the environment, and cuts the old content of the port file.
(defun %jki-try-jack-in (token)
  "What JACK-IN does with TOKEN in the environment: :REFUSED (no server) or :STARTED."
  (let ((old (dotcl:getenv "DOTCL_DAP_TOKEN"))
        (old-port-file (dotcl:getenv "DOTCL_DAP_PORT_FILE")))
    (unwind-protect
         (progn
           (dotcl:unsetenv "DOTCL_DAP_PORT_FILE")
           (if token (dotcl:setenv "DOTCL_DAP_TOKEN" token) (dotcl:unsetenv "DOTCL_DAP_TOKEN"))
           (let ((started (handler-case (progn (dotcl-dap:jack-in) :started)
                            (error () :refused))))
             (list started (and dotcl-dap:*server* t)
                   (dotcl:getenv "DOTCL_DAP_TOKEN"))))
      (ignore-errors (dotcl-dap:stop-server))
      (if old (dotcl:setenv "DOTCL_DAP_TOKEN" old) (dotcl:unsetenv "DOTCL_DAP_TOKEN"))
      (if old-port-file (dotcl:setenv "DOTCL_DAP_PORT_FILE" old-port-file) (dotcl:unsetenv "DOTCL_DAP_PORT_FILE")))))

(deftest dotcl-dap-jack-in.token-is-required
  (list (%jki-try-jack-in nil) (%jki-try-jack-in "")
        (%jki-try-jack-in "123456789012345") (%jki-try-jack-in "1234567890123456"))
  ((:refused nil nil) (:refused nil nil) (:refused nil nil) (:started t nil)))

(deftest dotcl-dap-jack-in.port-file-old-content-is-cut
  (let ((file (regression-temp-file "jki-port-long")))
    (with-open-file (f file :direction :output :if-exists :supersede)
      (write-string "99999999999999999999999999 old content that is long" f))
    (dotcl-dap::%write-port-file file 12)
    (with-open-file (f file) (list (read-line f nil) (read-line f nil))))
  ("12" nil))
