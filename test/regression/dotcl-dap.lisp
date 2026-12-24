;;; The dotcl-dap contrib, driven by a DAP client over loopback: attach, a
;;; function breakpoint hit on a worker thread, stackTrace / scopes /
;;; variables / evaluate on the stopped thread, continue. Only the worker
;;; stops: the main thread and a second worker keep running meanwhile.
;;;
;;; A second session covers a self-recursive function loaded from a file
;;; (only its outer call stops until it is defined again, then every call
;;; does), a function redefined while its breakpoint is set, and conditions: the
;;; "uncaught" exception filter stops the thread, and a restart resumes it.
;;;
;;; Every read has a socket receive timeout and every wait an upper bound, so
;;; a regression fails the test instead of hanging the suite.

(require "dotcl-dap")
(require "dotcl-bsd-sockets")

(defun dap-test-target (x y) (+ x y))
(defun dap-test-caller-free (n) (* n 100))
(let ((dotcl:*emit-frame-locals* t))
  (eval '(defun dap-test-caller (n) (let ((m (* n 10))) (1+ (dap-test-target n m))))))

(defvar *dap-test-seq* 0)
(defvar *dap-last-request* nil)

(defun %dap-connect (port)
  "Connect to the adapter on loopback, retrying until it accepts (an upper
bound of a minute, so a slow start is waited out and a dead server still fails)."
  (let ((deadline (+ (get-universal-time) 60)) (last nil))
    (loop
      (handler-case
          (let ((socket (dotcl-bsd-sockets:tcp-connect "127.0.0.1" port :timeout 5)))
            (setf (dotcl-bsd-sockets:sockopt-receive-timeout socket) 90)
            (return socket))
        (error (e)
          (setf last e)
          (when (> (get-universal-time) deadline) (error last))
          (sleep 0.2))))))
(defvar *dap-test-events* '())

(defun %dap-send (stream command &rest arguments)
  (let ((seq (incf *dap-test-seq*)))
    (setf *dap-last-request* (format nil "~A (seq ~D)" command seq))
    (dotcl-dap::write-message
     stream (list :obj "seq" seq "type" "request" "command" command
                  "arguments" (cons :obj arguments)))
    seq))

(defun %dap-read (stream)
  (let ((m (dotcl-dap::read-message stream)))
    (unless m (error "DAP test: connection closed"))
    m))

(defun %dap-request (stream command &rest arguments)
  "Send a request and return its response, keeping the events that arrive first."
  (let ((seq (apply #'%dap-send stream command arguments)))
    (loop for m = (%dap-read stream)
          do (if (and (equal (dotcl-dap::jget m "type") "response")
                      (eql (dotcl-dap::jget m "request_seq") seq))
                 (return m)
                 (setf *dap-test-events* (append *dap-test-events* (list m)))))))

(defun %dap-event (stream name)
  (let ((seen (find name *dap-test-events*
                    :key (lambda (m) (dotcl-dap::jget m "event")) :test #'equal)))
    (if seen
        (progn (setf *dap-test-events* (remove seen *dap-test-events*)) seen)
        (loop for m = (%dap-read stream)
              when (equal (dotcl-dap::jget m "event") name) do (return m)))))

(defvar *dap-log* (make-string-output-stream))
(defvar *dap-log-text* "")

(defun %dap-log-lines ()
  (dotcl-thread:with-lock-held (dotcl-dap::*log-lock*)
    (setf *dap-log-text*
          (concatenate 'string *dap-log-text* (get-output-stream-string *dap-log*))))
  (let ((lines '()) (start 0))
    (loop for nl = (position #\Newline *dap-log-text* :start start)
          while nl do (push (subseq *dap-log-text* start nl) lines) (setf start (1+ nl)))
    (nreverse lines)))

(defun %dap-wait-log (prefix)
  (loop repeat 500
        do (let ((hit (find-if (lambda (l) (eql 0 (search prefix l))) (%dap-log-lines))))
             (when hit (return hit)))
           (sleep 0.01)))

(defun %dap-body (m key) (dotcl-dap::jget (dotcl-dap::jget m "body") key))

(defun %dap-stopped-and-announced (stream)
  "The next stopped event, and whether a thread started event for its thread
came before it. The other events read on the way are kept for %DAP-EVENT."
  (let ((started '()) (kept '()))
    (flet ((take (m)
             (cond ((equal (dotcl-dap::jget m "event") "stopped") m)
                   (t (when (and (equal (dotcl-dap::jget m "event") "thread")
                                 (equal (%dap-body m "reason") "started"))
                        (push (%dap-body m "threadId") started))
                      (push m kept)
                      nil))))
      (let ((stopped (or (loop for m = (pop *dap-test-events*) while m
                               thereis (take m))
                         (loop thereis (take (%dap-read stream))))))
        (setf *dap-test-events* (append (nreverse kept) *dap-test-events*))
        (values stopped (and (member (%dap-body stopped "threadId") started) t))))))

(defvar *dap-top-id* nil)

(defun %dap-scenario ()
  (let* ((server (progn (setf dotcl-dap:*log-stream* *dap-log*)
                        (dotcl-dap:start-server :port 0)))
         (socket (%dap-connect (dotcl-dap:server-port server)))
         (stream (progn
                   ;; A reply is waited for up to 90 seconds: the adapter's code runs
                   ;; for the first time here, on a loaded machine in a Debug build,
                   ;; and one slow runner took more than 10 seconds for a single
                   ;; request. The bound only matters when the adapter is dead.
                   (setf (dotcl-bsd-sockets:sockopt-receive-timeout socket) 90)
                   (dotcl-bsd-sockets:socket-make-stream
                    socket :element-type '(unsigned-byte 8))))
         (out '())
         (spinning t)
         (spins 0)
         (worker nil)
         (spinner nil))
    (flet ((note (key value) (push (cons key value) out)))
      (unwind-protect
           (let ((init (%dap-request stream "initialize" "adapterID" "dotcl"
                                       "clientName" "Test Client")))
             (note :connected (and (%dap-wait-log "dotcl-dap: client connected from 127.0.0.1:") t))
             (note :initialize (list (dotcl-dap::jget init "success")
                                     (%dap-body init "supportsFunctionBreakpoints")))
             (note :initialized (and (%dap-event stream "initialized") t))
             (note :attach (dotcl-dap::jget (%dap-request stream "attach") "success"))
             (let ((out (%dap-event stream "output")))
               (note :output-event (list (%dap-body out "category")
                                         (let ((text (%dap-body out "output")))
                                           (and (eql 0 (search "Attached to dotcl " text))
                                                (search "(pid " text)
                                                t)))))
             (note :attached-log (%dap-wait-log "dotcl-dap: attached"))
             (let ((r (%dap-request stream "setFunctionBreakpoints"
                                    "breakpoints" (vector (list :obj "name" "dap-test-target")
                                                          (list :obj "name" "no-such-fn-here")))))
               (note :breakpoints (map 'list (lambda (b) (dotcl-dap::jget b "verified"))
                                       (%dap-body r "breakpoints"))))
             (%dap-request stream "setExceptionBreakpoints" "filters" #())
             (%dap-request stream "configurationDone")
             (let ((threads (%dap-body (%dap-request stream "threads") "threads")))
               (note :attach-threads
                     (list (and (plusp (length threads)) t)
                           (and (find (dotcl-dap::thread-id (dotcl:current-thread)) threads
                                      :key (lambda (th) (dotcl-dap::jget th "id")))
                                t)
                           (equal (dotcl-dap::jget (elt threads 0) "id")
                                  (dotcl-dap::thread-id (dotcl:current-thread)))
                           (and (find "dap-server" threads
                                      :key (lambda (th) (dotcl-dap::jget th "name"))
                                      :test #'equal)
                                t))))
             (setf spinner (dotcl-thread:make-thread
                            (lambda () (loop while spinning do (incf spins) (sleep 0.01)))
                            :name "dap-test-spinner"))
             (setf worker (dotcl-thread:make-thread (lambda () (dap-test-caller 4))
                                                    :name "dap-test-worker"))
             (multiple-value-bind (stopped announced) (%dap-stopped-and-announced stream)
              (note :announced-before-stop announced)
              (let ((tid (%dap-body stopped "threadId")))
               (note :stopped (list (%dap-body stopped "reason")
                                    (%dap-body stopped "allThreadsStopped")))
               (let ((event (%dap-event stream "thread")))
                 (note :thread-event (list (%dap-body event "reason")
                                           (integerp (%dap-body event "threadId")))))
               (note :running-stack
                     (let ((id (dotcl-dap::thread-id spinner)))
                       (let ((r (%dap-request stream "stackTrace" "threadId" id)))
                         (list (dotcl-dap::jget r "success")
                               (length (%dap-body r "stackFrames"))))))
               ;; The others still run while the worker is stopped.
               (let ((before spins))
                 (sleep 0.3)
                 (note :others-run (list (> spins before)
                                         (dap-test-caller-free 2)
                                         (dotcl-thread:thread-alive-p worker))))
               (note :threads
                     (and (find tid (%dap-body (%dap-request stream "threads") "threads")
                                :key (lambda (th) (dotcl-dap::jget th "id")))
                          t))
               (let* ((frames (%dap-body (%dap-request stream "stackTrace" "threadId" tid)
                                         "stackFrames"))
                      (names (map 'list (lambda (f) (dotcl-dap::jget f "name")) frames))
                      (top (dotcl-dap::jget (aref frames 0) "id"))
                      (caller (find-if (lambda (f)
                                         (search "DAP-TEST-CALLER" (dotcl-dap::jget f "name")))
                                       frames)))
                 (setf *dap-top-id* top)
                 (note :top-frame (first names))
                 (note :caller-frame (and caller (dotcl-dap::jget caller "name")))
                 (let* ((scope (aref (%dap-body (%dap-request stream "scopes" "frameId" top)
                                                "scopes")
                                     0))
                        (vars (%dap-body (%dap-request stream "variables" "variablesReference"
                                                       (dotcl-dap::jget scope "variablesReference"))
                                         "variables")))
                   (note :variables (map 'list (lambda (v)
                                                 (list (dotcl-dap::jget v "name")
                                                       (dotcl-dap::jget v "value")))
                                         vars)))
                 (flet ((ev (expr &optional frame)
                          (let ((r (if frame
                                       (%dap-request stream "evaluate" "expression" expr
                                                     "frameId" frame "context" "repl")
                                       (%dap-request stream "evaluate" "expression" expr
                                                     "context" "repl"))))
                            (if (eq (dotcl-dap::jget r "success") t)
                                (%dap-body r "result")
                                (list :failed (dotcl-dap::jget r "message"))))))
                   (flet ((comp (text col &optional frame)
                            (let ((r (if frame
                                         (%dap-request stream "completions" "text" text "column" col "frameId" frame)
                                         (%dap-request stream "completions" "text" text "column" col))))
                              (map 'list (lambda (i) (list (dotcl-dap::jget i "label") (dotcl-dap::jget i "text")
                                                           (dotcl-dap::jget i "type") (dotcl-dap::jget i "start")
                                                           (dotcl-dap::jget i "length")))
                                   (%dap-body r "targets")))))
                     (note :completions
                           (list (find "x" (comp "(+ x" 5 top) :key #'first :test #'equal)
                                 (find "car" (comp "(ca" 4) :key #'first :test #'equal)
                                 (find "cl:car" (comp "(cl:ca" 7) :key #'second :test #'equal)
                                 (find "cl-user::dap-test-target" (comp "(cl-user::dap-test-t" 21) :key #'second :test #'equal)
                                 (find ":version" (comp "(list :ver" 11) :key #'second :test #'equal)
                                 (comp "(zzqq-no-such" 14)
                                 (comp "" 1))))
                   (note :eval-top (ev "(+ x y)" top))
                   (note :eval-thread (ev "(dotcl:thread-name (dotcl:current-thread))" top))
                   (note :eval-no-frame (ev "(+ 1 2)"))
                   (note :eval-error (car (ev "(car 5)" top)))
                   (when caller
                     (note :eval-caller (ev "(list n m)" (dotcl-dap::jget caller "id"))))))
               (let* ((scope (aref (%dap-body (%dap-request stream "scopes" "frameId" *dap-top-id*)
                                              "scopes")
                                   0))
                      (ref (dotcl-dap::jget scope "variablesReference")))
                 (flet ((set-var (name value)
                          (let ((r (%dap-request stream "setVariable" "variablesReference" ref
                                                 "name" name "value" value)))
                            (if (eq (dotcl-dap::jget r "success") t)
                                (list (%dap-body r "value") (%dap-body r "type"))
                                (list :failed (dotcl-dap::jget r "message")))))
                        (vars ()
                          (map 'list (lambda (v) (list (dotcl-dap::jget v "name")
                                                       (dotcl-dap::jget v "value")))
                               (%dap-body (%dap-request stream "variables"
                                                        "variablesReference" ref)
                                          "variables"))))
                   (note :set-variable
                         (list (set-var "X" "(* 2 y)") (vars)
                               (%dap-body (%dap-request stream "evaluate" "expression" "(+ x y)"
                                                        "frameId" *dap-top-id* "context" "repl")
                                          "result")
                               (car (set-var "NOPE" "1"))
                               (car (set-var "X" "(car 5)"))
                               (car (set-var "X" "("))
                               (vars)))))
               (note :continue (dotcl-dap::jget (%dap-request stream "continue" "threadId" tid)
                                                "success"))
               (note :not-stopped-after-continue
                     (not (member worker (dotcl-dap:stopped-threads))))
               (let ((r (%dap-request stream "evaluate" "expression" "(+ 1 2)"
                                      "frameId" *dap-top-id* "context" "hover")))
                 (note :eval-stale (list (dotcl-dap::jget r "success")
                                         (and (search "no longer valid"
                                                      (or (dotcl-dap::jget r "message") ""))
                                              t))))
               (note :worker-result (dotcl-thread:thread-join worker))
               (note :stop-log (%dap-wait-log "dotcl-dap: thread"))
               (note :disconnect (dotcl-dap::jget (%dap-request stream "disconnect") "success"))
               (note :disconnected-log (%dap-wait-log "dotcl-dap: client disconnected"))
               (note :after-disconnect (dap-test-target 1 2)))))
        (setf spinning nil)
        (when spinner (dotcl-thread:thread-join spinner))
        (ignore-errors (close stream))
        (dotcl-dap:stop-server server)
        (setf dotcl-dap:*log-stream* nil)))
    (nreverse out)))


(defvar *dap-client-errors* '())

;;; An error on this thread would reach the "uncaught" filter of the session it
;;; is the client of, and wait there for itself.
(defun %dap-guard (scenario)
  (handler-case (funcall scenario)
    (error (e)
      ;; Name the request the error came after and the events still unread,
      ;; so a timeout says where the conversation stopped.
      (push (format nil "~A [after request ~A; ~D unread events~@[: ~A~]]"
                    e *dap-last-request* (length *dap-test-events*)
                    (and *dap-test-events*
                         (mapcar (lambda (m) (or (dotcl-dap::jget m "event")
                                                 (dotcl-dap::jget m "command")))
                                 *dap-test-events*)))
            *dap-client-errors*)
      ;; And what the adapter was doing: its own log and the threads alive now.
      (push (format nil "adapter log: ~{~A~^ | ~}; threads: ~{~A~^, ~}"
                    (last (ignore-errors (%dap-log-lines)) 12)
                    (mapcar (lambda (th) (or (ignore-errors (dotcl-thread:thread-name th)) "?"))
                            (ignore-errors (dotcl:all-threads))))
            *dap-client-errors*)
      nil)))

(defvar *dap-result* (%dap-guard #'%dap-scenario))

(defun %dap-get (key) (cdr (assoc key *dap-result*)))

(deftest dotcl-dap.initialize
  (list (%dap-get :initialize) (%dap-get :initialized) (%dap-get :attach))
  ((t t) t t))

(deftest dotcl-dap.function-breakpoints
  (%dap-get :breakpoints)
  (t :false))

(deftest dotcl-dap.stopped-only-this-thread
  (%dap-get :stopped)
  ("function breakpoint" :false))

(deftest dotcl-dap.others-keep-running
  (%dap-get :others-run)
  (t 200 t))

(deftest dotcl-dap.threads
  (%dap-get :threads)
  t)

(deftest dotcl-dap.top-frame
  (%dap-get :top-frame)
  "(DAP-TEST-TARGET 4 40)")

(deftest dotcl-dap.top-frame-variables
  (%dap-get :variables)
  (("X" "4") ("Y" "40")))

(deftest dotcl-dap.evaluate-in-frame
  (list (%dap-get :eval-top) (%dap-get :eval-thread)
        (%dap-get :eval-no-frame) (%dap-get :eval-error))
  ("44" "\"dap-test-worker\"" "3" :failed))

;;; Debug Console completion: a frame variable, a function of the session's package, the same through a
;;; package prefix (single and double colon), a keyword; nothing for an unknown prefix or an empty text.
(deftest dotcl-dap.completions
  (%dap-get :completions)
  (("x" "x" "variable" 3 1)
   ("car" "car" "function" 1 2)
   ("car" "cl:car" "function" 1 5)
   ("dap-test-target" "cl-user::dap-test-target" "function" 1 19)
   ("version" ":version" "keyword" 6 4)
   nil nil))

(deftest dotcl-dap.set-variable
  (%dap-get :set-variable)
  (("80" "(INTEGER 80 80)") (("X" "80") ("Y" "40")) "120" :failed :failed :failed
    (("X" "80") ("Y" "40"))))

(deftest dotcl-dap.evaluate-stale-frame
  (%dap-get :eval-stale)
  (:false t))

(deftest dotcl-dap.continue
  (list (%dap-get :continue) (%dap-get :worker-result))
  (t 45))

(deftest dotcl-dap.not-stopped-after-continue
  (%dap-get :not-stopped-after-continue)
  t)

(deftest dotcl-dap.disconnect-restores
  (list (%dap-get :disconnect) (%dap-get :after-disconnect))
  (t 3))

(deftest dotcl-dap.attach-threads
  (%dap-get :attach-threads)
  (t t t t))

(deftest dotcl-dap.thread-event
  (%dap-get :thread-event)
  ("started" t))

(deftest dotcl-dap.thread-announced-before-stop
  (%dap-get :announced-before-stop)
  t)

(deftest dotcl-dap.running-thread-stack
  (%dap-get :running-stack)
  (t 0))

(deftest dotcl-dap.log-connect
  (%dap-get :connected)
  t)

(deftest dotcl-dap.log-attach
  (%dap-get :attached-log)
  "dotcl-dap: attached (Test Client)")

(deftest dotcl-dap.log-stop
  (%dap-get :stop-log)
  "dotcl-dap: thread \"dap-test-worker\" stopped at DAP-TEST-TARGET (function breakpoint)")

(deftest dotcl-dap.log-disconnect
  (%dap-get :disconnected-log)
  "dotcl-dap: client disconnected")

(deftest dotcl-dap.output-event
  (%dap-get :output-event)
  ("console" t))

;;; The caller's locals are recorded only by compiled code.
(deftest-compiled-only dotcl-dap.caller-frame
  (list (%dap-get :caller-frame) (%dap-get :eval-caller))
  ("(DAP-TEST-CALLER 4)" "(4 40)"))

;;; Second session.

(defparameter *dap-fixture* "test/regression/dap-fixture-tmp.lisp")

(with-open-file (s *dap-fixture* :direction :output :if-exists :supersede)
  (write-line "(in-package :cl-user)" s)
  (write-line "" s)
  (write-line "(defun dap-rec-fact (n) (if (<= n 1) 1 (* n (dap-rec-fact (1- n)))))" s)
  (write-line "(defun dap-rec-edited (n) (if (<= n 1) 1 (* n (dap-rec-edited (1- n)))))" s))
(load *dap-fixture*)
;; The file is edited after it was loaded: the DEFUN of DAP-REC-EDITED now has another lambda list.
(with-open-file (s *dap-fixture* :direction :output :if-exists :supersede)
  (write-line "(in-package :cl-user)" s)
  (write-line "" s)
  (write-line "(defun dap-rec-fact (n) (if (<= n 1) 1 (* n (dap-rec-fact (1- n)))))" s)
  (write-line "(defun dap-rec-edited (n extra) (if (<= n 1) 1 (* n (dap-rec-edited (1- n) extra))))" s))

;; A function of another package: its condition and the expressions evaluated in its frame are read in the
;; package its source was written in (a session package of CL-USER reads DAP-PKG-HELPER as another symbol).
(defparameter *dap-pkg-fixture* "test/regression/dap-fixture-pkg-tmp.lisp")
(with-open-file (s *dap-pkg-fixture* :direction :output :if-exists :supersede)
  (write-line "(defpackage :dap-pkg-test (:use :cl))" s)
  (write-line "(in-package :dap-pkg-test)" s)
  (write-line "(defun dap-pkg-helper (x) (* x 100))" s)
  (write-line "(defun dap-pkg-fn (n) (+ n 1))" s))
(load *dap-pkg-fixture*)

;; A function loaded from a FASL has no lambda expression either; the file and line it was compiled from
;; are recorded in the FASL.
(defparameter *dap-fasl-fixture* "test/regression/dap-fixture-fasl-tmp.lisp")
(when (find :dotcl-emit *features*)
  (with-open-file (s *dap-fasl-fixture* :direction :output :if-exists :supersede)
    (write-line "(in-package :cl-user)" s)
    (write-line "" s)
    (write-line "(defun dap-rec-fasl (n) (if (<= n 1) 1 (* n (dap-rec-fasl (1- n)))))" s))
  (load (compile-file *dap-fasl-fixture*)))

(defun dap-redef-target (x) (* x 2))
(eval '(defun dap-rec-no-source (n) (if (<= n 1) 1 (* n (dap-rec-no-source (1- n))))))
(defun dap-err-fn (x)
  (restart-case (error "dap test failure ~A" x)
    (use-value (v) (list :used v))))
(defun dap-cerror-fn ()
  (cerror "Go on." "dap test soft error")
  :after)
(defvar *dap-unbound-var*)
(defun dap-unbound-fn () *dap-unbound-var*)
(defun dap-missing-call () (dap-no-such-runtime-fn 7))

(defun %dap-open (server)
  (let ((socket (%dap-connect (dotcl-dap:server-port server))))
    (dotcl-bsd-sockets:socket-make-stream socket :element-type '(unsigned-byte 8))))

(defun %dap-join (thread &optional (seconds 20))
  "THREAD's result, or :TIMEOUT when it is still running after SECONDS."
  (loop repeat (* seconds 100)
        while (dotcl-thread:thread-alive-p thread)
        do (sleep 0.01))
  (if (dotcl-thread:thread-alive-p thread)
      :timeout
      (dotcl-thread:thread-join thread)))

(defun %dap-run-out (stream thread &optional (seconds 20))
  "Continue THREAD each time it stops until it finishes. Returns the number
of stops after the first and THREAD's result."
  (let ((stops 0))
    (loop repeat (* seconds 100)
          while (dotcl-thread:thread-alive-p thread)
          do (if (member thread (dotcl-dap:stopped-threads))
                 (let ((tid (%dap-body (%dap-event stream "stopped") "threadId")))
                   (incf stops)
                   (%dap-request stream "continue" "threadId" tid))
                 (sleep 0.01)))
    (list stops (%dap-join thread 1))))

(defun %dap-top-frame (stream tid)
  (aref (%dap-body (%dap-request stream "stackTrace" "threadId" tid) "stackFrames") 0))

(defun %dap-scenario-2 ()
  (setf *dap-test-events* '())
  (let* ((server (dotcl-dap:start-server :port 0))
         (stream (%dap-open server))
         (out '()))
    (flet ((note (key value) (push (cons key value) out))
           (ok (r) (dotcl-dap::jget r "success"))
           (stopped ()
             (let ((m (%dap-event stream "stopped")))
               (values (%dap-body m "threadId") m)))
           (worker (fn) (dotcl-thread:make-thread fn :name "dap-test-worker-2")))
      (unwind-protect
           (let ((init (%dap-request stream "initialize" "adapterID" "dotcl")))
             (note :filters (map 'list (lambda (f) (dotcl-dap::jget f "filter"))
                                 (%dap-body init "exceptionBreakpointFilters")))
             (%dap-request stream "attach")
             (let ((r (%dap-request stream "setFunctionBreakpoints"
                                    "breakpoints" (vector (list :obj "name" "dap-rec-fact")
                                                          (list :obj "name" "dap-redef-target")
                                                          (list :obj "name" "dap-rec-no-source")
                                                          (list :obj "name" "dap-rec-edited")
                                                          (list :obj "name" "dap-rec-fasl")
                                                          (list :obj "name" "dap-pkg-test::dap-pkg-fn"
                                                                "condition" "(= (dap-pkg-helper n) 300)")))))
               (note :bp2 (map 'list (lambda (b) (list (dotcl-dap::jget b "verified")
                                                       (and (dotcl-dap::jget b "message") t)))
                               (subseq (%dap-body r "breakpoints") 0 4)))
               (note :fasl-bp (let ((b (aref (%dap-body r "breakpoints") 4)))
                                (list (dotcl-dap::jget b "verified") (dotcl-dap::jget b "message"))))
               (note :edited-message (dotcl-dap::jget (aref (%dap-body r "breakpoints") 3) "message")))
             (note :notinline (dotcl:global-notinline-p 'dap-rec-fact))
             (note :exception-filters
                   (ok (%dap-request stream "setExceptionBreakpoints"
                                     "filters" (vector "uncaught"))))
             (%dap-request stream "configurationDone")
             ;; Compiled before the breakpoint: only the outer call stops.
             (let ((w (worker (lambda () (dap-rec-fact 3)))))
               (let* ((tid (stopped))
                      (top (%dap-top-frame stream tid)))
                 (note :source (list (file-namestring
                                      (dotcl-dap::jget (dotcl-dap::jget top "source") "path"))
                                     (dotcl-dap::jget top "line")))
                 (%dap-request stream "continue" "threadId" tid))
               ;; Whether the inner calls stop too depends on how the body was
               ;; compiled (they do when the evaluator calls through the name).
               (let ((r (%dap-run-out stream w)))
                 (note :before-redefinition (second r))
                 (note :before-redefinition-stops (first r))))
             ;; A condition and an evaluate written with the symbols of the function's own package.
             (let ((w (worker (lambda () (list (dap-pkg-test::dap-pkg-fn 2) (dap-pkg-test::dap-pkg-fn 3))))))
               (let* ((tid (stopped)) (top (%dap-top-frame stream tid))
                      (ev (%dap-request stream "evaluate" "expression" "(dap-pkg-helper (+ n 4))"
                                        "frameId" (dotcl-dap::jget top "id") "context" "repl")))
                 (note :pkg-stop (list (dotcl-dap::jget top "name") (%dap-body ev "result")))
                 (%dap-request stream "continue" "threadId" tid))
               (note :pkg-result (%dap-join w)))
             ;; A function loaded from a FASL: its inner calls stop too (the DEFUN is read again from the
             ;; source file the FASL records).
             (when (find :dotcl-emit *features*)
               (let ((w (worker (lambda () (dap-rec-fasl 3)))))
                 (let ((tid (stopped)))
                   (%dap-request stream "continue" "threadId" tid))
                 (let ((r (%dap-run-out stream w)))
                   (note :fasl-stops (first r))
                   (note :fasl-result (second r)))))
             ;; Defined again while the breakpoint is set: each recursive call stops.
             (eval '(defun dap-rec-fact (n) (if (<= n 1) 1 (* n (dap-rec-fact (1- n))))))
             (let ((w (worker (lambda () (dap-rec-fact 3))))
                   (tops '()))
               (dotimes (i 3)
                 (let* ((tid (stopped))
                        (top (%dap-top-frame stream tid)))
                   (push (dotcl-dap::jget top "name") tops)
                   (%dap-request stream "continue" "threadId" tid)))
               (note :recursion (nreverse tops))
               (note :recursion-result (%dap-join w)))
             ;; A definition made while the breakpoint is set is wrapped too.
             (eval '(defun dap-redef-target (x) (* x 3)))
             (let ((w (worker (lambda () (dap-redef-target 5)))))
               (let ((tid (stopped)))
                 (note :redefined-top (dotcl-dap::jget (%dap-top-frame stream tid) "name"))
                 (%dap-request stream "continue" "threadId" tid))
               (note :redefined-result (%dap-join w)))
             ;; An unhandled error: exceptionInfo, the restarts, then USE-VALUE.
             (let ((w (worker (lambda () (dap-err-fn 1)))))
               (multiple-value-bind (tid m) (stopped)
                 (note :exception-stop (list (%dap-body m "reason") (%dap-body m "description")))
                 (note :exception-frames
                       (map 'list (lambda (f) (dotcl-dap::jget f "name"))
                            (%dap-body (%dap-request stream "stackTrace" "threadId" tid)
                                       "stackFrames")))
                 (let ((info (%dap-request stream "exceptionInfo" "threadId" tid)))
                   (note :exception-info (list (%dap-body info "exceptionId")
                                               (%dap-body info "description"))))
                 (let* ((restarts (%dap-body (%dap-request stream "dotcl/restarts" "threadId" tid)
                                             "restarts"))
                        (names (map 'list (lambda (r) (dotcl-dap::jget r "name")) restarts)))
                   (note :restart-names (and (member "USE-VALUE" names :test #'string=) t))
                   (let ((listing (%dap-request stream "evaluate" "expression" ":restarts"
                                                "context" "repl")))
                     (note :restarts-command (and (search "USE-VALUE" (%dap-body listing "result"))
                                                  t)))
                   (let* ((top (dotcl-dap::jget (%dap-top-frame stream tid) "id"))
                          (scopes (%dap-body (%dap-request stream "scopes" "frameId" top)
                                             "scopes")))
                     (note :scopes (map 'list (lambda (sc) (dotcl-dap::jget sc "name")) scopes)))
                   (note :bad-restart
                         (ok (%dap-request stream "dotcl/invokeRestart" "threadId" tid
                                           "index" 99)))
                   (note :invoke-restart
                         (ok (%dap-request stream "dotcl/invokeRestart" "threadId" tid
                                           "index" (position "USE-VALUE" names :test #'string=)
                                           "argumentText" " (* 6 7) ")))))
               (note :restart-result (%dap-join w)))
             ;; The same through evaluate.
             (let ((w (worker (lambda () (dap-err-fn 2)))))
               (stopped)
               (let ((r (%dap-request stream "evaluate" "expression" ":restart 0 :via-evaluate"
                                      "context" "repl")))
                 (note :evaluate-restart (ok r)))
               (note :evaluate-restart-result (%dap-join w)))
             ;; The runtime's own restarts reach DAP: unbound variable.
             (makunbound '*dap-unbound-var*)
             (let ((w (worker #'dap-unbound-fn)))
               (let* ((tid (stopped))
                      (restarts (%dap-body (%dap-request stream "dotcl/restarts"
                                                         "threadId" tid)
                                           "restarts"))
                      (names (map 'list (lambda (r) (dotcl-dap::jget r "name"))
                                  restarts)))
                 (note :unbound-restart-names
                       (list (and (member "USE-VALUE" names :test #'string=) t)
                             (and (member "STORE-VALUE" names :test #'string=) t)))
                 (note :unbound-restart
                       (ok (%dap-request stream "dotcl/invokeRestart"
                                         "threadId" tid
                                         "index" (position "USE-VALUE" names
                                                           :test #'string=)
                                         "argumentText" " 41 "))))
               (note :unbound-restart-result (%dap-join w)))
             ;; The runtime's own restarts reach DAP: undefined function.
             (let ((w (worker #'dap-missing-call)))
               (let* ((tid (stopped))
                      (restarts (%dap-body (%dap-request stream "dotcl/restarts"
                                                         "threadId" tid)
                                           "restarts"))
                      (names (map 'list (lambda (r) (dotcl-dap::jget r "name"))
                                  restarts)))
                 (note :undefined-restart-names
                       (list (and (member "USE-VALUE" names :test #'string=) t)
                             (and (find-if (lambda (n) (search "RETURN-VALUE" n))
                                           names)
                                  t)
                             (and (member "CONTINUE" names :test #'string=) t)))
                 (note :undefined-restart
                       (ok (%dap-request stream "dotcl/invokeRestart"
                                         "threadId" tid
                                         "index" (position "USE-VALUE" names
                                                           :test #'string=)
                                         "argumentText" " (lambda (x) (* x 6)) "))))
               (note :undefined-restart-result (%dap-join w)))
             ;; Continue takes CONTINUE when there is one.
             (let ((w (worker #'dap-cerror-fn)))
               (let ((tid (stopped)))
                 (%dap-request stream "continue" "threadId" tid))
               (note :continue-restart (%dap-join w)))
             ;; The "error" filter stops where the error is signaled, handled or not.
             (%dap-request stream "setExceptionBreakpoints" "filters" (vector "uncaught" "error"))
             (note :bos-set (eq (dotcl:symbol-global-value '*break-on-signals*) 'error))
             (let ((w (worker (lambda () (handler-case (dap-err-fn 4) (error () :handled))))))
               (multiple-value-bind (tid m) (stopped)
                 (note :signal-stop (list (%dap-body m "reason") (%dap-body m "description")))
                 (note :signal-break-mode
                       (%dap-body (%dap-request stream "exceptionInfo" "threadId" tid) "breakMode"))
                 (note :signal-restarts
                       (and (find "USE-VALUE"
                                  (map 'list (lambda (r) (dotcl-dap::jget r "name"))
                                       (%dap-body (%dap-request stream "dotcl/restarts"
                                                                "threadId" tid)
                                                  "restarts"))
                                  :test #'string=)
                            t))
                 (%dap-request stream "continue" "threadId" tid))
               (note :signal-continue (%dap-join w))
               (note :signal-stops-left (length (dotcl-dap:stopped-threads))))
             (let ((w (worker (lambda () (handler-case (dap-err-fn 5) (error () :handled))))))
               (let ((tid (stopped)))
                 (%dap-request stream "evaluate" "expression" ":restart 0 :picked" "context" "repl")
                 (note :signal-restart tid))
               (note :signal-restart-result (%dap-join w)))
             (note :signal-then-unhandled
                   (let ((w (worker (lambda () (dap-err-fn 6)))))
                     (let ((tid (stopped)))
                       (%dap-request stream "continue" "threadId" tid))
                     ;; First chance at the signal, second chance when nothing handled it.
                     (let ((tid (stopped)))
                       (%dap-request stream "evaluate" "expression" ":restart 0 :end" "context" "repl")
                       (list (integerp tid) (%dap-join w)))))
             (%dap-request stream "setExceptionBreakpoints" "filters" (vector "uncaught"))
             (note :bos-restored (null (dotcl:symbol-global-value '*break-on-signals*)))
             ;; Clearing the breakpoints puts the definitions and proclamations back.
             (%dap-request stream "setFunctionBreakpoints" "breakpoints" #())
             (note :cleared (list (dap-redef-target 5) (dap-rec-fact 4)
                                  (dotcl:global-notinline-p 'dap-rec-fact)))
             (%dap-request stream "disconnect")
             (note :hook-restored (not (eq (dotcl:symbol-global-value '*debugger-hook*)
                                           #'dotcl-dap::%debugger-hook))))
        (ignore-errors (close stream))
        (dotcl-dap:stop-server server)))
    (nreverse out)))

(defvar *dap-result-2* (%dap-guard #'%dap-scenario-2))
(ignore-errors (delete-file *dap-fixture*))
(ignore-errors (delete-file *dap-pkg-fixture*))
(ignore-errors (delete-file *dap-fasl-fixture*))
(ignore-errors (delete-file (make-pathname :type "fasl" :defaults *dap-fasl-fixture*)))

(defun %dap-get-2 (key) (cdr (assoc key *dap-result-2*)))

(deftest dotcl-dap.exception-filter-offered
  (list (%dap-get-2 :filters) (%dap-get-2 :exception-filters))
  (("uncaught" "error") t))

(deftest dotcl-dap.breakpoint-on-recursive-function
  (list (mapcar #'first (%dap-get-2 :bp2)) (%dap-get-2 :notinline))
  ((t t t t) t))

;;; Cross references, which tell a function that calls itself, are recorded by
;;; the compiler: a DEFUN is compiled whenever there is an emitter, a DEFUN
;;; given to EVAL only in compiled mode.
;;; A function loaded from a file has no lambda expression, but its DEFUN is read again from the file
;;; it was recorded in: no message, and the inner calls stop before any redefinition.
(deftest-emitting-only dotcl-dap.breakpoint-on-recursive-function-message
  (second (first (%dap-get-2 :bp2)))
  nil)

(deftest-emitting-only dotcl-dap.self-calls-of-a-loaded-function-stop
  (%dap-get-2 :before-redefinition-stops)
  2)

;;; A file edited after the load is not put in the loaded function's place: another lambda list is refused
;;; with a message that says so, and the breakpoint still stops the outer call.
(deftest-emitting-only dotcl-dap.edited-file-is-not-recompiled
  (let ((m (%dap-get-2 :edited-message)))
    (list (and (search "another lambda list" m) t)
          (and (search "do not stop until it is defined again" m) t)
          (fourth (%dap-get-2 :bp2))))
  (t t (t t)))

;;; The same for a function loaded from a FASL.
(deftest dotcl-dap.condition-and-evaluate-use-the-package-of-the-frame
  (list (%dap-get-2 :pkg-stop) (%dap-get-2 :pkg-result))
  (("(DAP-PKG-TEST::DAP-PKG-FN 3)" "700") (3 4)))

(deftest-emitting-only dotcl-dap.self-calls-of-a-fasl-function-stop
  (list (%dap-get-2 :fasl-bp) (%dap-get-2 :fasl-stops) (%dap-get-2 :fasl-result))
  ((t nil) 2 6))

(deftest-compiled-only dotcl-dap.breakpoint-on-recursive-function-without-source
  (third (%dap-get-2 :bp2))
  (t t))

(deftest dotcl-dap.self-calls-stop
  (list (%dap-get-2 :before-redefinition) (%dap-get-2 :recursion) (%dap-get-2 :recursion-result))
  (6 ("(DAP-REC-FACT 3)" "(DAP-REC-FACT 2)" "(DAP-REC-FACT 1)") 6))

(deftest dotcl-dap.frame-source
  (%dap-get-2 :source)
  ("dap-fixture-tmp.lisp" 3))

(deftest dotcl-dap.redefinition-stops
  (list (%dap-get-2 :redefined-top) (%dap-get-2 :redefined-result))
  ("(DAP-REDEF-TARGET 5)" 15))

(deftest dotcl-dap.exception-stop
  (list (%dap-get-2 :exception-stop) (%dap-get-2 :exception-info))
  (("exception" "dap test failure 1") ("SIMPLE-ERROR" "dap test failure 1")))

(deftest dotcl-dap.exception-frames
  (first (%dap-get-2 :exception-frames))
  "(DAP-ERR-FN 1)")

(deftest dotcl-dap.restarts
  (list (%dap-get-2 :restart-names) (%dap-get-2 :restarts-command) (%dap-get-2 :scopes))
  (t t ("Locals" "Condition" "Restarts")))

(deftest dotcl-dap.invoke-restart
  (list (%dap-get-2 :bad-restart) (%dap-get-2 :invoke-restart) (%dap-get-2 :restart-result))
  (:false t (:used 42)))

(deftest dotcl-dap.restart-through-evaluate
  (list (%dap-get-2 :evaluate-restart) (%dap-get-2 :evaluate-restart-result))
  (t (:used :via-evaluate)))

(deftest dotcl-dap.unbound-variable-restarts
  (list (%dap-get-2 :unbound-restart-names)
        (%dap-get-2 :unbound-restart)
        (%dap-get-2 :unbound-restart-result))
  ((t t) t 41))

(deftest dotcl-dap.undefined-function-restarts
  (list (%dap-get-2 :undefined-restart-names)
        (%dap-get-2 :undefined-restart)
        (%dap-get-2 :undefined-restart-result))
  ((t t t) t 42))

(deftest dotcl-dap.continue-takes-continue-restart
  (%dap-get-2 :continue-restart)
  :after)

(deftest dotcl-dap.signal-stop
  (list (%dap-get-2 :bos-set) (%dap-get-2 :signal-stop) (%dap-get-2 :signal-break-mode)
        (%dap-get-2 :signal-restarts) (%dap-get-2 :signal-continue)
        (%dap-get-2 :signal-stops-left))
  (t ("exception" "dap test failure 4") "always" t :handled 0))

(deftest dotcl-dap.signal-restart
  (%dap-get-2 :signal-restart-result)
  (:used :picked))

(deftest dotcl-dap.signal-then-unhandled-stops-again
  (list (%dap-get-2 :signal-then-unhandled) (%dap-get-2 :bos-restored))
  ((t (:used :end)) t))

(deftest dotcl-dap.cleared
  (list (%dap-get-2 :cleared) (%dap-get-2 :hook-restored))
  ((15 24 nil) t))

;;; Third session: line breakpoints in a file that was loaded.

(defparameter *dap-line-fixture* "test/regression/dap-line-fixture-tmp.lisp")

(with-open-file (s *dap-line-fixture* :direction :output :if-exists :supersede)
  (format s "(in-package :cl-user)~%~%(defun dap-line-fn (x)~%  (let ((y (* x 2)))~%    (dap-line-note y)~%    (+ y~%       (dap-line-helper x))))~%~%(defun dap-line-helper (z) (* z 100))~%(defun dap-line-note (v) v)~%"))
(load *dap-line-fixture*)

;; A caller without step points of its own.
(defun dap-line-outer () (dap-line-fn 3) (dap-line-after-outer))
(defun dap-line-after-outer () :done)

(defun %dap-scenario-3 ()
  (setf *dap-test-events* '())
  (let* ((server (dotcl-dap:start-server :port 0))
         (stream (%dap-open server))
         (path (namestring (truename *dap-line-fixture*)))
         (out '()))
    (flet ((note (key value) (push (cons key value) out))
           (stopped ()
             (let ((m (%dap-event stream "stopped")))
               (values (%dap-body m "threadId") m))))
      (unwind-protect
           (progn
             (%dap-request stream "initialize" "adapterID" "dotcl")
             (%dap-request stream "attach")
             (let ((r (%dap-request stream "setBreakpoints"
                                    "source" (list :obj "path" path)
                                    "breakpoints" (map 'vector (lambda (n) (list :obj "line" n))
                                                       '(1 3 5 7 9)))))
               (note :line-bps (map 'list (lambda (b) (list (dotcl-dap::jget b "line")
                                                            (dotcl-dap::jget b "verified")))
                                    (%dap-body r "breakpoints"))))
             (%dap-request stream "configurationDone")
             (when (find :dotcl-emit *features*)
               (let ((w (dotcl-thread:make-thread (lambda () (dap-line-fn 3))
                                                  :name "dap-test-worker-3"))
                     (stops '()))
                 (dotimes (i 3)
                   (multiple-value-bind (tid m) (stopped)
                     (let* ((top (%dap-top-frame stream tid))
                            (fid (dotcl-dap::jget top "id"))
                            (scope (aref (%dap-body (%dap-request stream "scopes" "frameId" fid)
                                                    "scopes")
                                         0))
                            (vars (%dap-body (%dap-request stream "variables" "variablesReference"
                                                           (dotcl-dap::jget scope "variablesReference"))
                                             "variables"))
                            (ev (%dap-request stream "evaluate"
                                              "expression" (format nil "(* 10 ~A)"
                                                                   (dotcl-dap::jget (aref vars 0) "name"))
                                              "frameId" fid "context" "repl")))
                       (push (list (%dap-body m "reason")
                                   (and (%dap-body m "hitBreakpointIds") t)
                                   (dotcl-dap::jget top "line")
                                   (file-namestring
                                    (dotcl-dap::jget (dotcl-dap::jget top "source") "path"))
                                   (map 'list (lambda (v) (list (dotcl-dap::jget v "name")
                                                                (dotcl-dap::jget v "value")))
                                        vars)
                                   (%dap-body ev "result"))
                             stops))
                     (%dap-request stream "continue" "threadId" tid)))
                 (note :line-stops (nreverse stops))
                 (note :line-result (second (%dap-run-out stream w))))
               ;; Stepping from a line breakpoint: next goes to the following
               ;; lines of the same function, then the function returns.
               (%dap-request stream "setBreakpoints" "source" (list :obj "path" path)
                             "breakpoints" (vector (list :obj "line" 5)))
               (let ((w (dotcl-thread:make-thread (lambda () (dap-line-fn 3))
                                                  :name "dap-test-worker-3s"))
                     (steps '()))
                 (dotimes (i 3)
                   (multiple-value-bind (tid m) (stopped)
                     (push (list (%dap-body m "reason")
                                 (dotcl-dap::jget (%dap-top-frame stream tid) "line"))
                           steps)
                     (%dap-request stream "next" "threadId" tid)))
                 (note :steps (nreverse steps))
                 (note :step-result (%dap-run-out stream w))))
             ;; stepOut of a function whose caller has no step points stops in the caller.
             (when (find :dotcl-emit *features*)
               (%dap-request stream "setBreakpoints" "source" (list :obj "path" path)
                             "breakpoints" (vector (list :obj "line" 5)))
               (let ((w (dotcl-thread:make-thread (lambda () (dap-line-outer))
                                                  :name "dap-test-worker-3o")))
                 (multiple-value-bind (tid m) (stopped)
                   (declare (ignore m))
                   (%dap-request stream "stepOut" "threadId" tid))
                 (multiple-value-bind (tid m) (stopped)
                   (note :step-out
                         (list (%dap-body m "reason")
                               (dotcl-dap::jget (%dap-top-frame stream tid) "name")))
                   (%dap-request stream "continue" "threadId" tid))
                 (note :step-out-result (%dap-run-out stream w))))
             (%dap-request stream "setBreakpoints" "source" (list :obj "path" path)
                           "breakpoints" #())
             (let ((w (dotcl-thread:make-thread (lambda () (dap-line-fn 1))
                                                :name "dap-test-worker-3b")))
               (note :line-cleared (%dap-run-out stream w)))
             (%dap-request stream "disconnect"))
        (ignore-errors (close stream))
        (dotcl-dap:stop-server server)))
    (nreverse out)))

(defvar *dap-result-3* (%dap-guard #'%dap-scenario-3))
(ignore-errors (delete-file *dap-line-fixture*))

(defun %dap-get-3 (key) (cdr (assoc key *dap-result-3*)))

(deftest-emitting-only dotcl-dap.line-breakpoints-verified
  (%dap-get-3 :line-bps)
  ((1 :false) (3 :false) (5 t) (7 t) (9 t)))

(deftest dotcl-dap.line-breakpoints-not-placed-without-emitter
  (if (emitting-mode-p)
      t
      (every (lambda (b) (eq (second b) :false)) (%dap-get-3 :line-bps)))
  t)

;;; Line 5 is the call in the LET body, line 7 the form that starts the next
;;; line, and line 9 the body of the helper it calls.
(deftest-emitting-only dotcl-dap.line-breakpoint-stops
  (%dap-get-3 :line-stops)
  (("breakpoint" t 5 "dap-line-fixture-tmp.lisp" (("X" "3") ("Y" "6")) "30")
   ("breakpoint" t 7 "dap-line-fixture-tmp.lisp" (("X" "3") ("Y" "6")) "30")
   ("breakpoint" t 9 "dap-line-fixture-tmp.lisp" (("Z" "3")) "30")))

(deftest-emitting-only dotcl-dap.line-breakpoint-continue
  (%dap-get-3 :line-result)
  306)

(deftest-emitting-only dotcl-dap.next
  (list (%dap-get-3 :steps) (%dap-get-3 :step-result))
  ((("breakpoint" 5) ("step" 6) ("step" 7)) (0 306)))

(deftest-emitting-only dotcl-dap.step-out-stops-in-an-uninstrumented-caller
  (%dap-get-3 :step-out)
  ("step" "(DAP-LINE-OUTER)"))

(deftest dotcl-dap.line-breakpoints-cleared
  (%dap-get-3 :line-cleared)
  (0 102))

;;; Fourth session: DEFMETHOD lines, and breakpoints that follow a file being
;;; loaded. The breakpoints are set before the file is first loaded; loading
;;; it places them (and tells the client), loading it again places them again.

(defparameter *dap-method-fixture* "test/regression/dap-method-fixture-tmp.lisp")

(with-open-file (s *dap-method-fixture* :direction :output :if-exists :supersede)
  (format s "(in-package :cl-user)~%~%(defgeneric dap-m-gf (x))~%(defmethod dap-m-gf ((x integer))~%  (let ((m (* x 7)))~%    (cons m 1)))~%(defmethod dap-m-gf ((x string))~%  (length x))~%(defmethod dap-m-gf :around ((x integer))~%  (list (call-next-method)))~%(defmacro dap-m-mac (a)~%  (list 'quote a))~%(defun dap-m-fn (x)~%  (let ((r (* x 2)))~%    (cons r 1)))~%"))

(defun %dap-stops-of (stream thread)
  "Run THREAD to its end, continuing at each stop. Returns (line locals) of
each stop, then the result."
  (let ((stops '()))
    (loop repeat 2000
          while (dotcl-thread:thread-alive-p thread)
          do (if (member thread (dotcl-dap:stopped-threads))
                 (let* ((tid (%dap-body (%dap-event stream "stopped") "threadId"))
                        (top (%dap-top-frame stream tid))
                        (scope (aref (%dap-body (%dap-request stream "scopes" "frameId"
                                                              (dotcl-dap::jget top "id"))
                                                "scopes")
                                     0))
                        (vars (%dap-body (%dap-request stream "variables" "variablesReference"
                                                       (dotcl-dap::jget scope "variablesReference"))
                                         "variables")))
                   (push (list (dotcl-dap::jget top "line")
                               (map 'list (lambda (v) (list (dotcl-dap::jget v "name")
                                                            (dotcl-dap::jget v "value")))
                                    vars))
                         stops)
                   (%dap-request stream "continue" "threadId" tid))
                 (sleep 0.01)))
    (list (nreverse stops) (%dap-join thread 1))))

(defun %dap-scenario-4 ()
  (setf *dap-test-events* '())
  (let* ((server (dotcl-dap:start-server :port 0))
         (stream (%dap-open server))
         (path (namestring (truename *dap-method-fixture*)))
         (original-load (fdefinition 'load))
         (out '()))
    (flet ((note (key value) (push (cons key value) out))
           (call (fn) (%dap-stops-of stream (dotcl-thread:make-thread fn :name "dap-test-worker-4")))
           (set-lines (lines)
             (let ((r (%dap-request stream "setBreakpoints"
                                    "source" (list :obj "path" path)
                                    "breakpoints" (map 'vector (lambda (n) (list :obj "line" n))
                                                       lines))))
               (map 'list (lambda (b) (list (dotcl-dap::jget b "line")
                                            (dotcl-dap::jget b "verified")))
                    (%dap-body r "breakpoints")))))
      (unwind-protect
           (progn
             (%dap-request stream "initialize" "adapterID" "dotcl")
             (%dap-request stream "attach")
             (note :before-load (set-lines '(6 8 10 12 15)))
             (%dap-request stream "configurationDone")
             (when (find :dotcl-emit *features*)
               (note :load-wrapped (not (eq (fdefinition 'load) original-load)))
               (load *dap-method-fixture*)
               (note :events
                     (sort (loop repeat 5
                                 collect (let ((b (%dap-body (%dap-event stream "breakpoint")
                                                             "breakpoint")))
                                           (list (dotcl-dap::jget b "line")
                                                 (dotcl-dap::jget b "verified"))))
                           #'< :key #'first))
               (note :primary (call (lambda () (dap-m-gf 3))))
               (note :string (call (lambda () (dap-m-gf "abc"))))
               (note :function (call (lambda () (dap-m-fn 4))))
               ;; An interpreted macro expander has no frame (`dotcl:backtrace-with-args` is empty inside it), so a stop
               ;; in it has nothing for stackTrace to show: the step is for the compiled evaluator.
               (note :macro (if (compiled-mode-p) (call (lambda () (eval '(dap-m-mac 5)))) :not-in-this-mode))
               (load *dap-method-fixture*)
               (note :after-reload (call (lambda () (dap-m-gf 3))))
               (note :function-after-reload (call (lambda () (dap-m-fn 4))))
               (set-lines '())
               (note :cleared (list (call (lambda () (dap-m-gf 3)))
                                    (call (lambda () (dap-m-gf "ab")))
                                    (length (generic-function-methods #'dap-m-gf))
                                    (call (lambda () (eval '(dap-m-mac 6)))))))
             (%dap-request stream "disconnect")
             (note :load-restored (eq (fdefinition 'load) original-load)))
        (ignore-errors (close stream))
        (dotcl-dap:stop-server server)
        (dotcl:without-package-locks (setf (fdefinition 'load) original-load))))
    (nreverse out)))

(defvar *dap-result-4* (%dap-guard #'%dap-scenario-4))
(ignore-errors (delete-file *dap-method-fixture*))

(defun %dap-get-4 (key) (cdr (assoc key *dap-result-4*)))

(deftest dotcl-dap.waiting-breakpoints-not-verified
  (mapcar #'second (%dap-get-4 :before-load))
  (:false :false :false :false :false))

(deftest-emitting-only dotcl-dap.load-places-breakpoints
  (list (%dap-get-4 :load-wrapped) (%dap-get-4 :events))
  (t ((6 t) (8 t) (10 t) (12 t) (15 t))))

;;; A line inside a DEFMACRO stops when the macro is expanded.
(deftest-compiled-only dotcl-dap.macro-breakpoint
  (%dap-get-4 :macro)
  (((12 (("A" "5")))) 5))

;;; The AROUND method (line 10) runs before the primary one (line 6).
(deftest-emitting-only dotcl-dap.method-breakpoints
  (list (%dap-get-4 :primary) (%dap-get-4 :string) (%dap-get-4 :function))
  ((((10 (("X" "3"))) (6 (("X" "3") ("M" "21")))) ((21 . 1)))
   (((8 (("X" "\"abc\"")))) 3)
   (((15 (("X" "4") ("R" "8")))) (8 . 1))))

(deftest-emitting-only dotcl-dap.reload-replaces-breakpoints
  (list (%dap-get-4 :after-reload) (%dap-get-4 :function-after-reload))
  ((((10 (("X" "3"))) (6 (("X" "3") ("M" "21")))) ((21 . 1)))
   (((15 (("X" "4") ("R" "8")))) (8 . 1))))

(deftest-emitting-only dotcl-dap.method-breakpoints-cleared
  (%dap-get-4 :cleared)
  ((nil ((21 . 1))) (nil 2) 3 (nil 6)))

(deftest dotcl-dap.file-functions-restored
  (%dap-get-4 :load-restored)
  t)

;;; Fifth session: a function breakpoint on a function loaded from a FASL whose
;;; parameter name the loading process has never interned (uninterned between
;;; COMPILE-FILE and LOAD, as in a fresh process reading a cached FASL).
;;; VARIABLES names the parameter as written, not as #:DAP-FASL-N.

(defun %dap-fasl-fixture ()
  (let ((src (regression-temp-file "dap-fasl-fixture.lisp")))
    (with-open-file (s src :direction :output :if-exists :supersede)
      (write-string "(in-package :cl-user)
(defun dap-fasl-fact (dap-fasl-n) (if (<= dap-fasl-n 1) 1 (* dap-fasl-n (dap-fasl-fact (1- dap-fasl-n)))))
" s))
    (let ((fasl (compile-file src :output-file (regression-temp-file "dap-fasl-fixture.fasl"))))
      (multiple-value-bind (sym status) (find-symbol "DAP-FASL-N" "CL-USER")
        (when status (unintern sym "CL-USER")))
      (load fasl))))

(defun %dap-scenario-5 ()
  (setf *dap-test-events* '())
  (%dap-fasl-fixture)
  (let* ((server (dotcl-dap:start-server :port 0))
         (stream (%dap-open server))
         (out '()))
    (unwind-protect
         (progn
           (%dap-request stream "initialize" "adapterID" "dotcl")
           (%dap-request stream "attach")
           (%dap-request stream "setFunctionBreakpoints"
                         "breakpoints" (vector (list :obj "name" "dap-fasl-fact")))
           (%dap-request stream "configurationDone")
           (let* ((fn (find-symbol "DAP-FASL-FACT" "CL-USER"))
                  (w (dotcl-thread:make-thread (lambda () (funcall fn 3))
                                               :name "dap-test-worker-5"))
                  (tid (%dap-body (%dap-event stream "stopped") "threadId"))
                  (top (dotcl-dap::jget (%dap-top-frame stream tid) "id"))
                  (scope (aref (%dap-body (%dap-request stream "scopes" "frameId" top) "scopes") 0))
                  (vars (%dap-body (%dap-request stream "variables" "variablesReference"
                                                 (dotcl-dap::jget scope "variablesReference"))
                                   "variables")))
             (push (cons :variables (map 'list (lambda (v) (list (dotcl-dap::jget v "name")
                                                                 (dotcl-dap::jget v "value")))
                                         vars))
                   out)
             (%dap-request stream "setFunctionBreakpoints" "breakpoints" #())
             (%dap-request stream "continue" "threadId" tid)
             (push (cons :result (%dap-join w)) out))
           (%dap-request stream "disconnect"))
      (ignore-errors (close stream))
      (dotcl-dap:stop-server server))
    (nreverse out)))

(defvar *dap-result-5* (when (emitting-mode-p) (%dap-guard #'%dap-scenario-5)))

(deftest-emitting-only dotcl-dap.fasl-function-variables
  (list (cdr (assoc :variables *dap-result-5*)) (cdr (assoc :result *dap-result-5*)))
  ((("DAP-FASL-N" "3")) 6))

;;; Sixth session: conditions, hit counts and log messages of function and
;;; line breakpoints. A hit that does not stop leaves the thread running.

(defparameter *dap-cond-fixture* "test/regression/dap-cond-fixture-tmp.lisp")

(with-open-file (s *dap-cond-fixture* :direction :output :if-exists :supersede)
  (format s "(in-package :cl-user)~%~%(defun dap-cond-sum (n)~%  (let ((total 0))~%    (dotimes (i n)~%      (setf total (+ total i)))~%    total))~%"))
(load *dap-cond-fixture*)

(defun dap-cond-fn (n) (* n 10))

(defun %dap-console-lines (stream)
  "The console output events read so far (a request flushes the ones sent
before it), as their lines, and the line of the first one's place."
  (%dap-request stream "threads")
  (let ((outs (remove-if-not (lambda (m)
                               (and (equal (dotcl-dap::jget m "event") "output")
                                    (equal (%dap-body m "category") "console")))
                             *dap-test-events*)))
    (setf *dap-test-events* '())
    (list (mapcar (lambda (m) (string-right-trim '(#\Newline) (%dap-body m "output"))) outs)
          (and outs (%dap-body (first outs) "line")))))

(defun %dap-collect (stream thunk expression)
  "Run THUNK on a new thread, continuing at each stop. Returns the value of
EXPRESSION in the top frame at each stop, THUNK's result, and the console
output."
  (setf *dap-test-events* '())
  (let ((w (dotcl-thread:make-thread thunk :name "dap-test-worker-6"))
        (stops '()))
    (loop repeat 2000
          while (dotcl-thread:thread-alive-p w)
          do (if (member w (dotcl-dap:stopped-threads))
                 (let* ((tid (%dap-body (%dap-stopped-and-announced stream) "threadId"))
                        (fid (dotcl-dap::jget (%dap-top-frame stream tid) "id")))
                   (push (%dap-body (%dap-request stream "evaluate" "expression" expression
                                                  "frameId" fid "context" "watch")
                                    "result")
                         stops)
                   (%dap-request stream "continue" "threadId" tid))
                 (sleep 0.01)))
    (list (nreverse stops) (%dap-join w 1) (%dap-console-lines stream))))

(defun %dap-scenario-6 ()
  (setf *dap-test-events* '())
  (let* ((server (dotcl-dap:start-server :port 0))
         (stream (%dap-open server))
         (path (namestring (truename *dap-cond-fixture*)))
         (out '()))
    (flet ((note (key value) (push (cons key value) out))
           (fbp (&rest keys)
             (%dap-request stream "setFunctionBreakpoints"
                           "breakpoints" (vector (list* :obj "name" "dap-cond-fn" keys))))
           (lbp (&rest keys)
             (%dap-request stream "setBreakpoints" "source" (list :obj "path" path)
                           "breakpoints" (vector (list* :obj "line" 6 keys))))
           (calls (n) (lambda () (loop for i from 1 to n collect (dap-cond-fn i)))))
      (unwind-protect
           (let ((init (%dap-request stream "initialize" "adapterID" "dotcl")))
             (note :capabilities
                   (mapcar (lambda (k) (%dap-body init k))
                           '("supportsConditionalBreakpoints" "supportsHitConditionalBreakpoints"
                             "supportsLogPoints")))
             (%dap-request stream "attach")
             (%dap-request stream "configurationDone")
             (fbp "condition" "(= n 3)")
             (note :condition (%dap-collect stream (calls 5) "n"))
             (note :hit-counts
                   (loop for hit in '("%2" "3" ">= 4" "<2")
                         collect (progn (fbp "hitCondition" hit)
                                        (first (%dap-collect stream (calls 5) "n")))))
             (fbp "condition" "(evenp n)" "hitCondition" "2")
             (note :condition-and-hit-count (first (%dap-collect stream (calls 6) "n")))
             (fbp "logMessage" "n={n} sq={(* n n)} {{x}}" "condition" "(oddp n)")
             (note :logpoint (%dap-collect stream (calls 4) "n"))
             (let ((b (aref (%dap-body (fbp "hitCondition" "often") "breakpoints") 0)))
               (note :bad-hit-count (list (dotcl-dap::jget b "verified")
                                          (and (search "hit count" (dotcl-dap::jget b "message")) t))))
             (fbp "condition" "(car n)")
             (let ((r (%dap-collect stream (calls 1) "n")))
               (note :failing-condition
                     (list (first r)
                           (and (some (lambda (l) (search "condition (car n) failed" l))
                                      (first (third r)))
                                t))))
             (%dap-request stream "setFunctionBreakpoints" "breakpoints" #())
             (when (find :dotcl-emit *features*)
               (let ((sum (lambda () (dap-cond-sum 5))))
                 (lbp "condition" "(= i 2)")
                 (note :line-condition (%dap-collect stream sum "(list i total)"))
                 (lbp "hitCondition" ">3")
                 (note :line-hit-count (first (%dap-collect stream sum "i")))
                 (lbp "logMessage" "i={i} total={total}")
                 (note :line-logpoint (%dap-collect stream sum "i"))))
             (%dap-request stream "setBreakpoints" "source" (list :obj "path" path)
                           "breakpoints" #())
             (%dap-request stream "disconnect"))
        (ignore-errors (close stream))
        (dotcl-dap:stop-server server)))
    (nreverse out)))

(defvar *dap-result-6* (%dap-guard #'%dap-scenario-6))
(ignore-errors (delete-file *dap-cond-fixture*))

(defun %dap-get-6 (key) (cdr (assoc key *dap-result-6*)))

(deftest dotcl-dap.breakpoint-capabilities
  (%dap-get-6 :capabilities)
  (t t t))

(deftest dotcl-dap.breakpoint-condition
  (%dap-get-6 :condition)
  (("3") (10 20 30 40 50) (() nil)))

(deftest dotcl-dap.breakpoint-hit-counts
  (list (%dap-get-6 :hit-counts) (%dap-get-6 :condition-and-hit-count))
  ((("2" "4") ("3") ("4" "5") ("1")) ("4")))

(deftest dotcl-dap.logpoint
  (first (%dap-get-6 :logpoint))
  ())

(deftest dotcl-dap.logpoint-output
  (list (second (%dap-get-6 :logpoint)) (first (third (%dap-get-6 :logpoint))))
  ((10 20 30 40) ("n=1 sq=1 {x}" "n=3 sq=9 {x}")))

(deftest dotcl-dap.breakpoint-bad-hit-count
  (%dap-get-6 :bad-hit-count)
  (:false t))

(deftest dotcl-dap.breakpoint-failing-condition-stops
  (%dap-get-6 :failing-condition)
  (("1") t))

(deftest-emitting-only dotcl-dap.line-breakpoint-condition
  (%dap-get-6 :line-condition)
  (("(2 1)") 10 (() nil)))

;;; Hits 4 and 5 are the passes with I = 3 and 4.
(deftest-emitting-only dotcl-dap.line-breakpoint-hit-count
  (%dap-get-6 :line-hit-count)
  ("3" "4"))

(deftest-emitting-only dotcl-dap.line-logpoint
  (%dap-get-6 :line-logpoint)
  (() 10 (("i=0 total=0" "i=1 total=0" "i=2 total=1" "i=3 total=3" "i=4 total=6") 6)))

(deftest dotcl-dap.client-errors
  *dap-client-errors*
  nil)

;;; A second client replaces the one attached: the first connection is closed
;;; and the second is served, with the breakpoints of the first gone.
(defun dap-test-replace-target (x) (* x 3))

(defun %dap-scenario-replace ()
  (let* ((server (dotcl-dap:start-server :port 0))
         (first-stream (%dap-open server))
         (worker nil)
         (out '()))
    (flet ((note (key value) (push (cons key value) out)))
      (unwind-protect
           (progn
             (%dap-request first-stream "initialize" "adapterID" "dotcl")
             (%dap-request first-stream "attach")
             (note :first-works
                   (dotcl-dap::jget (%dap-request first-stream "threads") "success"))
             ;; A thread stopped for the first client, and its breakpoint.
             (%dap-request first-stream "setFunctionBreakpoints"
                           "breakpoints" (vector (list :obj "name" "dap-test-replace-target")))
             (setf worker (dotcl-thread:make-thread (lambda () (dap-test-replace-target 5))
                                                    :name "dap-test-replace-worker"))
             (note :stopped-for-first
                   (and (loop repeat 500
                              thereis (member worker (dotcl-dap:stopped-threads))
                              do (sleep 0.01))
                        t))
             (let ((second-stream (%dap-open server)))
               (unwind-protect
                    (progn
                      (note :first-closed
                            (handler-case (progn (loop repeat 20 do (%dap-read first-stream)) :open)
                              (error () :closed)))
                      (%dap-request second-stream "initialize" "adapterID" "dotcl")
                      (note :second-attach
                            (dotcl-dap::jget (%dap-request second-stream "attach") "success"))
                      (note :second-works
                            (dotcl-dap::jget (%dap-request second-stream "threads") "success"))
                      ;; The stopped thread was let go, and the first client's
                      ;; breakpoint went with it.
                      (note :old-thread-released (%dap-join worker 10))
                      (note :breakpoint-gone
                            (list (%dap-join (dotcl-thread:make-thread
                                              (lambda () (dap-test-replace-target 6))
                                              :name "dap-test-replace-worker-2")
                                             10)
                                  (dotcl-dap:stopped-threads)))
                      (%dap-request second-stream "disconnect"))
                 (ignore-errors (close second-stream)))))
        (ignore-errors (close first-stream))
        (dotcl-dap:stop-server server)))
    (nreverse out)))

(defvar *dap-result-replace* (%dap-guard #'%dap-scenario-replace))

(deftest dotcl-dap.new-client-replaces-the-attached-one
  (mapcar (lambda (k) (cdr (assoc k *dap-result-replace*)))
          '(:first-works :first-closed :second-attach :second-works))
  (t :closed t t))

(deftest dotcl-dap.new-client-releases-stopped-threads-and-breakpoints
  (mapcar (lambda (k) (cdr (assoc k *dap-result-replace*)))
          '(:stopped-for-first :old-thread-released :breakpoint-gone))
  (t 15 (18 nil)))

;;; A token, launch as attach, and the editor requests dotcl/eval and dotcl/loadFile.

(defun %dap-ok (m) (eq (dotcl-dap::jget m "success") t))
(defun %dap-message (m) (dotcl-dap::jget m "message"))
(defun %dap-values (m) (coerce (or (%dap-body m "values") #()) 'list))
(defun %dap-closed-p (stream)
  (handler-case (progn (%dap-read stream) :open) (error () :closed)))

(defun %dap-token-scenario ()
  (let* ((log (make-string-output-stream))
         (server (let ((dotcl-dap:*log-stream* log))
                   (dotcl-dap:start-server :port 0 :token "s3cret-token")))
         (out '()))
    (flet ((note (key value) (push (cons key value) out))
           (fresh ()
             (let ((s (%dap-open server)))
               (%dap-request s "initialize" "adapterID" "dotcl")
               s)))
      (unwind-protect
           (progn
             ;; before attaching nothing but initialize is served
             (let ((s (fresh)))
               (note :before-auth (%dap-ok (%dap-request s "threads")))
               (note :before-auth-eval (%dap-ok (%dap-request s "dotcl/eval" "text" "(+ 1 2)")))
               (ignore-errors (close s)))
             ;; a wrong token is refused and the connection is closed
             (let ((s (fresh)))
               (note :wrong-token (%dap-ok (%dap-request s "attach" "token" "nope")))
               (note :wrong-token-closed (%dap-closed-p s))
               (ignore-errors (close s)))
             ;; no token at all
             (let ((s (fresh)))
               (note :missing-token (%dap-ok (%dap-request s "attach")))
               (ignore-errors (close s)))
             ;; the right token on attach and on launch
             (let ((s (fresh)))
               (note :attach-token (%dap-ok (%dap-request s "attach" "token" "s3cret-token")))
               (note :threads-after (%dap-ok (%dap-request s "threads")))
               (%dap-request s "disconnect")
               (ignore-errors (close s)))
             (let ((s (fresh)))
               (setf *dap-test-events* '())
               (note :launch-token (%dap-ok (%dap-request s "launch" "token" "s3cret-token")))
               (let ((o (%dap-event s "output")))
                 (note :launch-output (and (search "Attached to dotcl " (%dap-body o "output")) t)))
               (note :launch-threads (%dap-ok (%dap-request s "threads")))
               (%dap-request s "disconnect")
               (ignore-errors (close s)))
             (note :token-not-logged
                   (not (search "s3cret-token" (get-output-stream-string log)))))
        (dotcl-dap:stop-server server)))
    (nreverse out)))

(defvar *dap-token-result* (%dap-guard #'%dap-token-scenario))

(deftest dotcl-dap.token-required-before-requests
  (mapcar (lambda (k) (cdr (assoc k *dap-token-result*)))
          '(:before-auth :before-auth-eval))
  (nil nil))

(deftest dotcl-dap.token-wrong-or-missing-is-refused
  (mapcar (lambda (k) (cdr (assoc k *dap-token-result*)))
          '(:wrong-token :wrong-token-closed :missing-token))
  (nil :closed nil))

(deftest dotcl-dap.token-right-attaches
  (mapcar (lambda (k) (cdr (assoc k *dap-token-result*)))
          '(:attach-token :threads-after))
  (t t))

(deftest dotcl-dap.launch-is-attach
  (mapcar (lambda (k) (cdr (assoc k *dap-token-result*)))
          '(:launch-token :launch-output :launch-threads))
  (t t t))

(deftest dotcl-dap.token-never-logged
  (cdr (assoc :token-not-logged *dap-token-result*))
  t)

(defvar *dap-editor-console* (make-string-output-stream))

(defvar *dap-console-so-far* "")

(defun %dap-console-text ()
  (setf *dap-console-so-far*
        (concatenate 'string *dap-console-so-far*
                     (get-output-stream-string *dap-editor-console*))))

(defpackage :dap-editor-test-pkg (:use :cl))

(defun %dap-editor-scenario ()
  (let* ((path (merge-pathnames "dap-editor-load.lisp" (regression-temp-dir/)))
         (server (let ((*standard-output* *dap-editor-console*)
                       (dotcl-dap:*log-stream* nil))
                   (dotcl-dap:start-server :port 0)))
         (s (%dap-open server))
         (out '()))
    (flet ((note (key value) (push (cons key value) out))
           (eval-text (text &rest more) (apply #'%dap-request s "dotcl/eval" "text" text more)))
      (unwind-protect
           (progn
             (%dap-request s "initialize" "adapterID" "dotcl")
             ;; no token configured: editor requests are served without an attach
             (let ((r (eval-text "(+ 1 2)")))
               (note :one-form (list (%dap-ok r) (%dap-values r) (%dap-body r "result"))))
             (let ((r (eval-text "(defvar *dap-editor-x* 5) (* *dap-editor-x* 2)")))
               (note :several-forms (list (%dap-ok r) (%dap-values r))))
             (let ((r (eval-text "(progn (princ \"hello-from-editor\") 7)")))
               (note :printing (list (%dap-ok r) (%dap-values r))))
             (let ((r (eval-text "(error \"boom-in-editor\")")))
               (note :error (list (%dap-ok r) (and (search "boom-in-editor" (%dap-message r)) t))))
             (let ((r (eval-text "(+ 10 20)")))
               (note :after-error (list (%dap-ok r) (%dap-values r))))
             (let ((r (eval-text "(+ 1")))
               (note :unreadable (%dap-ok r)))
             (let ((r (eval-text "(package-name *package*)" "package" "DAP-EDITOR-TEST-PKG")))
               (note :package-argument (list (%dap-ok r) (%dap-values r))))
             (let ((r (eval-text "(in-package :cl-user) (package-name *package*)" "package" "DAP-EDITOR-TEST-PKG")))
               (note :in-package-in-text (list (%dap-ok r) (%dap-values r))))
             (let ((r (eval-text "1" "package" "NO-SUCH-PACKAGE-HERE")))
               (note :unknown-package (%dap-ok r)))
             (let ((r (%dap-request s "dotcl/eval")))
               (note :no-text (%dap-ok r)))
             ;; a long evaluation does not hold up the next request: the short one answers first
             (let* ((slow (%dap-send s "dotcl/eval" "text" "(progn (sleep 2) :slow-done)"))
                    (fast (%dap-send s "dotcl/eval" "text" ":fast-done"))
                    (order '()))
               (loop repeat 2
                     do (let ((m (%dap-read s)))
                          (when (equal (dotcl-dap::jget m "type") "response")
                            (push (dotcl-dap::jget m "request_seq") order))))
               (setf order (nreverse order))
               (note :not-held-up (equal order (list fast slow))))
             ;; load a file
             (with-open-file (f path :direction :output :if-exists :supersede)
               (format f "(defvar *dap-editor-loaded* 42)~%(format t \"loading-the-file~~%\")~%"))
             (let ((r (%dap-request s "dotcl/loadFile" "path" (namestring path))))
               (note :load-file (list (%dap-ok r)
                                      (eql 42 (symbol-value (find-symbol "*DAP-EDITOR-LOADED*" "CL-USER"))))))
             (let ((r (%dap-request s "dotcl/loadFile"
                                    "path" (namestring (merge-pathnames "no-such-file.lisp" (regression-temp-dir/))))))
               (note :load-missing (list (%dap-ok r) (and (search "does not exist" (%dap-message r)) t))))
             (let ((r (%dap-request s "dotcl/loadFile")))
               (note :load-no-path (%dap-ok r)))
             (let ((text (%dap-console-text)))
               (note :console-echo (and (search "CL-USER> (+ 1 2)" text) t))
               (note :console-values (and (search (format nil "~%3~%") text) t))
               (note :console-output (and (search "hello-from-editor" text) t))
               (note :console-error (and (search "; Error: boom-in-editor" text) t))
               (note :console-load (and (search "loading-the-file" text) (search "; loading " text) t))))
        (ignore-errors (close s))
        (dotcl-dap:stop-server server)
        (ignore-errors (delete-file path))))
    (nreverse out)))

(defvar *dap-editor-result* (%dap-guard #'%dap-editor-scenario))
(defun %dap-editor-get (&rest keys)
  (mapcar (lambda (k) (cdr (assoc k *dap-editor-result*))) keys))

(deftest dotcl-dap.eval-one-form
  (%dap-editor-get :one-form)
  ((t ("3") "3")))

(deftest dotcl-dap.eval-several-forms-answers-the-last
  (%dap-editor-get :several-forms)
  ((t ("10"))))

(deftest dotcl-dap.eval-output-and-values
  (%dap-editor-get :printing :console-output)
  ((t ("7")) t))

(deftest dotcl-dap.eval-error-is-reported-and-repl-goes-on
  (%dap-editor-get :error :after-error :console-error)
  ((nil t) (t ("30")) t))

(deftest dotcl-dap.eval-unreadable-text-fails
  (%dap-editor-get :unreadable)
  (nil))

(deftest dotcl-dap.eval-package
  (%dap-editor-get :package-argument :in-package-in-text :unknown-package)
  ((t ("\"DAP-EDITOR-TEST-PKG\"")) (t ("\"COMMON-LISP-USER\"")) nil))

(deftest dotcl-dap.eval-needs-text
  (%dap-editor-get :no-text)
  (nil))

(deftest dotcl-dap.eval-does-not-hold-up-the-next-request
  (%dap-editor-get :not-held-up)
  (t))

(deftest dotcl-dap.eval-is-shown-on-the-console
  (%dap-editor-get :console-echo :console-values)
  (t t))

(deftest dotcl-dap.load-file
  (%dap-editor-get :load-file :console-load)
  ((t t) t))

(deftest dotcl-dap.load-file-errors
  (%dap-editor-get :load-missing :load-no-path)
  ((nil t) nil))

;;; A condition is compiled once per breakpoint spec and called with the
;;; frame's variables on every hit.

(defun %dap-cond-frame (&rest bindings)
  (dotcl-dap::make-frame :id 0 :name "F" :locals bindings))

(deftest dotcl-dap.condition-compiled-once
  (let* ((spec (dotcl-dap::make-hit-spec :condition "(> n 2)"))
         (package (find-package "CL-USER"))
         (a (dotcl-dap::%eval-condition spec "(> n 2)" (%dap-cond-frame (cons 'n 3)) package))
         (fn (third (dotcl-dap::hit-spec-compiled spec)))
         (b (dotcl-dap::%eval-condition spec "(> n 2)" (%dap-cond-frame (cons 'n 1)) package))
         (same (eq fn (third (dotcl-dap::hit-spec-compiled spec))))
         (c (dotcl-dap::%eval-condition spec "(> n 2)"
                                        (%dap-cond-frame (cons 'n 5) (cons 'm 0)) package)))
    (list (and a t) b same (and c t)))
  (t nil t t))

(deftest dotcl-dap.condition-repeated-hits-are-cheap
  (let* ((spec (dotcl-dap::make-hit-spec :condition "(= n 99)"))
         (package (find-package "CL-USER"))
         (frame (%dap-cond-frame (cons 'n 3)))
         (start (get-internal-real-time)))
    (dotimes (i 2000) (dotcl-dap::%eval-condition spec "(= n 99)" frame package))
    ;; 2000 hits in under half a second: 250 us each at most; a read and a
    ;; compile on every hit took about 190 us on its own.
    (< (- (get-internal-real-time) start) (* 0.5 internal-time-units-per-second)))
  t)
