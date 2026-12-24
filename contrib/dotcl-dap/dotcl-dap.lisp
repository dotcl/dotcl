;;; dotcl-dap.lisp: a Debug Adapter Protocol server inside a running dotcl.
;;;
;;;   (require "dotcl-dap")
;;;   (dotcl-dap:start-server :port 4711)
;;;
;;; With :TOKEN, a client must send the same string as arguments.token of its
;;; attach or launch request before any other request (but initialize and
;;; disconnect) is served. The custom requests dotcl/eval and dotcl/loadFile
;;; run Lisp code from an editor on a thread of its own, showing the text,
;;; the output and the values on the console of the REPL that started the
;;; server.
;;;
;;; A DAP client attaches over TCP. A function breakpoint, or a condition
;;; that would enter the debugger, stops only the thread it happens on; the
;;; REPL and every other thread keep running. While a thread is stopped,
;;; evaluate runs on that thread with the frame's variables bound, and a
;;; thread stopped on a condition can be resumed through one of its restarts.

(require "dotcl-thread")
(require "dotcl-socket")
(require "dotcl-bsd-sockets")
(require "dotcl-jsonrpc")

(defpackage :dotcl-dap
  (:use :cl :dotcl-jsonrpc)
  (:export #:start-server #:stop-server #:server-port #:*server*
           #:stopped-threads #:*log-stream* #:jack-in #:attached-p))

(in-package :dotcl-dap)

;;; The server and its one session.

(defstruct server socket thread port (session nil) (owner nil)
  (acceptor nil) (pending '()) (closed nil) (token nil) (gate-stream nil))

(defstruct session
  stream
  (lock (dotcl-thread:make-lock "dap-session"))
  (seq 0)
  (open t)
  (client nil)
  (known nil)
  (watcher nil)
  (token nil)
  (attached nil)
  (backlog (quote ()))
  (authenticated t)
  (eval-count 0)
  (package (find-package "CL-USER")))

(defvar *server* nil)

(defvar *log-stream* t
  "Where the server reports connections and stops, one line each. T means the
*STANDARD-OUTPUT* of the caller of START-SERVER; NIL keeps it silent.")

(defvar *start-output* nil)

(defvar *log-lock* (dotcl-thread:make-lock "dap-log"))

(defun %log (control &rest args)
  (let ((stream (cond ((eq *log-stream* t) *start-output*)
                      (t *log-stream*))))
    (when stream
      (ignore-errors
       (dotcl-thread:with-lock-held (*log-lock*)
         (format stream "dotcl-dap: ~?~%" control args)
         (finish-output stream))))))

(defun %address-text (address)
  (or (ignore-errors
       (if (and (vectorp address) (every #'integerp address))
           (if (= (length address) 4)
               (format nil "~{~D~^.~}" (coerce address 'list))
               (format nil "~(~{~2,'0X~}~)" (coerce address 'list)))
           (princ-to-string address)))
      "unknown address"))

(defun %stop-function-name (stop)
  (let* ((f (first (stop-frames stop)))
         (name (and f (frame-name f))))
    (if (stringp name)
        (let ((start (if (and (plusp (length name)) (char= (char name 0) #\()) 1 0)))
          (subseq name start (or (position-if (lambda (c) (member c '(#\Space #\)))) name :start start)
                                 (length name))))
        (princ-to-string name))))

(defun %log-stop (stop)
  (%log "thread ~S stopped at ~A (~A)"
        (or (ignore-errors (dotcl:thread-name (stop-thread stop))) "thread")
        (%stop-function-name stop)
        (if (stop-condition stop)
            (format nil "exception: ~A" (%condition-text (stop-condition stop)))
            (stop-reason stop))))

;; Everything below is guarded by *state-lock*.
(defvar *state-lock* (dotcl-thread:make-lock "dap-state"))
(defvar *thread-ids* (make-hash-table :test 'eq))
(defvar *next-thread-id* 0)
(defvar *breakpoints* '() "List of BP structures currently installed.")
(defvar *next-id* 0)
(defvar *stops* '() "Threads stopped at a breakpoint, as STOP structures.")
(defvar *frames* (make-hash-table) "frame id -> (stop . frame)")
(defvar *exception-filters* '() "The exception breakpoint filters the client enabled.")
(defvar *previous-debugger-hook* nil)
(defvar *hook-installed* nil)
(defvar *signal-hook-installed* nil)
(defvar *previous-break-on-signals* nil)
(defvar *var-refs* (make-hash-table) "variablesReference -> list of (name . value)")
(defvar *var-ref-frames* (make-hash-table)
  "variablesReference of a frame's Locals -> the frame's entry in *FRAMES*")

(defun %new-id ()
  (dotcl-thread:with-lock-held (*state-lock*) (incf *next-id*)))

(defun thread-id (thread)
  (dotcl-thread:with-lock-held (*state-lock*)
    (or (gethash thread *thread-ids*)
        (setf (gethash thread *thread-ids*) (incf *next-thread-id*)))))

(defvar *internal-threads* '() "Threads of this package, kept out of THREADS.")

(defun %thread-name (thread)
  (let ((name (ignore-errors (dotcl:thread-name thread))))
    (if (and (stringp name) (plusp (length name))) name "thread")))

(defun %visible-threads ()
  "The live Lisp threads a client should see: the thread that started the
server (the REPL) first, then every other Lisp thread, the server's own
included, and the stopped ones. VS Code draws no row for the only thread of
a session while it runs, so the server's thread keeps the REPL in view."
  (let* ((owner (and *server* (server-owner *server*)))
         (owner (and owner (ignore-errors (dotcl:thread-alive-p owner)) owner))
         (threads (remove-duplicates
                   (append (ignore-errors (dotcl:all-threads))
                           (stopped-threads))))
         (others (sort (set-difference (remove owner threads) *internal-threads*)
                       #'< :key #'thread-id)))
    (if owner (cons owner others) others)))

(defun %thread-json (thread)
  (list :obj "id" (thread-id thread) "name" (%thread-name thread)))

(defvar *announce-lock* (dotcl-thread:make-lock "dap-announce"))

(defun %announce-threads (session)
  "Send thread started / exited events for the change since the last call."
  (dotcl-thread:with-lock-held (*announce-lock*)
    (let* ((now (%visible-threads))
           (before (session-known session)))
      (setf (session-known session) now)
      (dolist (th now)
        (unless (member th before)
          (%event session "thread" (list :obj "reason" "started" "threadId" (thread-id th)))))
      (dolist (th before)
        (unless (member th now)
          (%event session "thread" (list :obj "reason" "exited" "threadId" (thread-id th))))))))

(defun %watch-threads (session)
  (let ((watcher (dotcl-thread:make-thread
                  (lambda ()
                    (loop while (session-open session)
                          do (sleep 0.25)
                             (when (session-open session)
                               (ignore-errors (%announce-threads session)))))
                  :name "dap-thread-watch")))
    (dotcl-thread:with-lock-held (*state-lock*) (push watcher *internal-threads*))
    (setf (session-watcher session) watcher)))

(defun %send (session message)
  (dotcl-thread:with-lock-held ((session-lock session))
    (when (session-open session)
      (setf message (list* :obj "seq" (incf (session-seq session)) (cdr message)))
      (handler-case (write-message (session-stream session) message)
        (error () (setf (session-open session) nil))))))

(defun %event (session event &optional body)
  (%send session (list :obj "type" "event" "event" event "body" (or body '(:obj)))))

(defun %respond (session request &key (success t) message body)
  (%send session (list :obj "type" "response"
                       "request_seq" (jget request "seq")
                       "success" (if success t :false)
                       "command" (jget request "command")
                       "message" message
                       "body" (or body '(:obj)))))

(defun %live-session ()
  (let ((s (and *server* (server-session *server*))))
    (and s (session-open s) s)))

;;; Function breakpoints: the function's definition is replaced by a wrapper
;;; that stops the calling thread before running the original. The name is
;;; proclaimed NOTINLINE meanwhile, so a definition compiled while the
;;; breakpoint is set calls itself through the wrapper too, and a watch on
;;; the name wraps each new definition.

(defstruct bp id name symbol original wrapper saved-inlinep spec)

(defstruct frame id name args locals file line package)

(defstruct stop
  thread thread-id reason bp condition restarts frames signaled
  (lock (dotcl-thread:make-lock "dap-stop"))
  (cv (dotcl-thread:make-condition-variable))
  (queue '()))

(defun %parameter-bindings (lambda-list args)
  "Pair the parameter names of LAMBDA-LIST with ARGS, as far as they go."
  (let ((out '()) (rest args) (mode :required))
    (dolist (p lambda-list)
      (cond ((member p '(&optional &rest &key &aux &body)) (setf mode p))
            ((member p lambda-list-keywords))
            (t (let ((sym (if (consp p) (if (consp (car p)) (cadar p) (car p)) p)))
                 (case mode
                   ((:required &optional)
                    (when rest (push (cons sym (pop rest)) out)))
                   ((&rest &body) (push (cons sym rest) out))
                   (&key (let ((tail (member (intern (symbol-name sym) "KEYWORD") rest)))
                           (when tail (push (cons sym (second tail)) out)))))))))
    (when (and rest (eq mode :required))
      (loop for a in rest for i from (length out)
            do (push (cons (format nil "ARG~D" i) a) out)))
    (nreverse out)))

(defvar *internal-frames* '("%BP-HIT" "%LINE-HIT" "%STEP-POINT" "%STOP-HERE" "%CAPTURE-FRAMES" "%DEBUGGER-HOOK" "%STEP-RETURN"))

(defun %frame-source (name)
  "The file and line where the function a frame named NAME runs was defined,
when exactly one recorded definition has that name."
  (let ((found '()))
    (dolist (package (list-all-packages))
      (let ((sym (find-symbol name package)))
        (when (and sym (fboundp sym) (not (member sym found)))
          (let ((loc (ignore-errors (dotcl:function-source-location sym))))
            (when (getf loc :file) (push sym found))))))
    (when (= (length found) 1)
      (let ((loc (dotcl:function-source-location (first found))))
        (values (getf loc :file) (getf loc :line) (symbol-package (first found)))))))

(defun %make-frame (&key name args locals)
  (multiple-value-bind (file line package) (and (stringp name) (%frame-source name))
    (make-frame :id (%new-id) :name name :args args :locals locals :file file :line line
                :package package)))

(defun %frame-package (frame default)
  "The package the code of FRAME was written in, so its variables and functions are read the way its source
reads them; DEFAULT (the session's package) for a frame without one."
  (or (and frame (frame-package frame)) default))

(defun %capture-frames (&optional skip-until)
  "The calling thread's frames below this package's own, innermost first.
With SKIP-UNTIL, also drop the frames up to and including the innermost one
whose name is in that list."
  (let* ((bt (loop for entry in (dotcl:backtrace-with-args)
                   for i from 0
                   collect (list* i entry)))
         (cut (and skip-until
                   (position-if (lambda (e) (member (second e) skip-until :test #'string=))
                                bt :from-end t))))
    (when cut (setf bt (nthcdr (1+ cut) bt)))
    (loop for (i name . args) in bt
          unless (member name *internal-frames* :test #'string=)
            collect (%make-frame :name name :args args :locals (dotcl:frame-locals i)))))

(defvar *in-stop* nil)

;;; A breakpoint's condition, hit count and log message are judged on the
;;; hitting thread, with the variables of the frame it would stop in.

(defstruct hit-spec condition hit-test log-message (hits 0) compiled)

(defun %blank-to-nil (string)
  (and (stringp string)
       (string/= "" (string-trim '(#\Space #\Tab #\Newline) string))
       string))

(defun %parse-hit-condition (text)
  "(op . n) for TEXT such as 5, =5, >= 5 or %3 (a bare number means =); NIL
when TEXT cannot be read."
  (let* ((s (string-trim '(#\Space #\Tab) text))
         (op (find-if (lambda (o) (and (<= (length o) (length s)) (string= o s :end2 (length o))))
                      '(">=" "<=" "==" ">" "<" "=" "%")))
         (n (ignore-errors (parse-integer s :start (length op)))))
    (when (and n (>= n 0) (not (and (equal op "%") (zerop n))))
      (cons (cond ((null op) "=") ((string= op "==") "=") (t op)) n))))

(defun %hit-matches-p (test n)
  (let ((m (cdr test)))
    (cond ((string= (car test) "=") (= n m))
          ((string= (car test) ">") (> n m))
          ((string= (car test) ">=") (>= n m))
          ((string= (car test) "<") (< n m))
          ((string= (car test) "<=") (<= n m))
          (t (zerop (mod n m))))))

(defun %make-hit-spec (source)
  "The spec of the DAP breakpoint SOURCE, or NIL when it has none; as a second
value, why it cannot be used."
  (let ((condition (%blank-to-nil (jget source "condition")))
        (hit (%blank-to-nil (jget source "hitCondition")))
        (log (%blank-to-nil (jget source "logMessage"))))
    (cond ((and hit (null (%parse-hit-condition hit)))
           (values nil (format nil "hit count ~S is not a number, =N, >N, >=N, <N, <=N or %N" hit)))
          ((or condition hit log)
           (make-hit-spec :condition condition
                         :hit-test (and hit (%parse-hit-condition hit))
                         :log-message log)))))

(defun %interpolate (text frame package)
  "TEXT with each {form} replaced by the value of the form in FRAME; {{ and }}
stand for braces."
  (with-output-to-string (out)
    (let ((i 0) (n (length text)))
      (loop while (< i n)
            do (let ((c (char text i)))
                 (cond ((and (char= c #\{) (< (1+ i) n) (char= (char text (1+ i)) #\{))
                        (write-char #\{ out) (incf i 2))
                       ((and (char= c #\}) (< (1+ i) n) (char= (char text (1+ i)) #\}))
                        (write-char #\} out) (incf i 2))
                       ((char= c #\{)
                        (let ((end (loop with depth = 0
                                         for j from (1+ i) below n
                                         do (case (char text j)
                                              (#\{ (incf depth))
                                              (#\} (if (zerop depth) (return j) (decf depth)))))))
                          (if (null end)
                              (progn (write-string text out :start i) (setf i n))
                              (let ((form (subseq text (1+ i) end)))
                                (write-string
                                 (handler-case
                                     (let ((*print-length* 20) (*print-level* 4))
                                       (format nil "~{~A~^ ~}"
                                               (multiple-value-list
                                                (%eval-in-frame form frame package))))
                                   (error (e) (format nil "<error: ~A>" (%condition-text e))))
                                 out)
                                (setf i (1+ end))))))
                       (t (write-char c out) (incf i))))))))

(defun %bp-output (session frame text)
  (let ((file (and frame (frame-file frame))))
    (%event session "output"
            (list* :obj "category" "console" "output" (format nil "~A~%" text)
                   (when file
                     (list "source" (list :obj "name" (file-namestring file)
                                          "path" (namestring file))
                           "line" (frame-line frame)))))))

(defun %eval-condition (spec condition frame package)
  "The value of the condition text CONDITION in FRAME. The condition is
compiled once per spec into a function of the frame's variable names, so a
condition that is false costs a call and not a read and a compile on every hit."
  (let* ((bindings (remove-duplicates (%frame-bindings frame package)
                                      :key #'car :from-end t))
         (names (mapcar #'car bindings))
         (cache (hit-spec-compiled spec)))
    (unless (and cache (eq (first cache) package) (equal (second cache) names))
      (let* ((*package* package)
             (form (let ((*read-eval* nil)) (read-from-string condition)))
             (fn (eval `(lambda ,names
                          (declare (ignorable ,@names))
                          ,form))))
        (setf cache (list package names fn)
              (hit-spec-compiled spec) cache)))
    (apply (third cache) (mapcar #'cdr bindings))))

(defun %bp-stops-p (session spec frame)
  "Whether a hit stops in FRAME: SPEC's condition holds there and its hit
count matches, and it is not a logpoint (whose message is output instead)."
  (let ((package (%frame-package frame (session-package session)))
        (*in-stop* t))
    (when (null spec) (return-from %bp-stops-p t))
    (let ((condition (hit-spec-condition spec)))
      (when condition
        (handler-case
            (unless (%eval-condition spec condition frame package)
              (return-from %bp-stops-p nil))
          (error (e)
            (%bp-output session frame
                        (format nil "breakpoint condition ~A failed: ~A"
                                condition (%condition-text e)))
            (return-from %bp-stops-p t)))))
    (let ((n (dotcl-thread:with-lock-held (*state-lock*) (incf (hit-spec-hits spec)))))
      (when (and (hit-spec-hit-test spec)
                 (not (%hit-matches-p (hit-spec-hit-test spec) n)))
        (return-from %bp-stops-p nil)))
    (let ((message (hit-spec-log-message spec)))
      (when message
        (%bp-output session frame (%interpolate message frame package))
        (return-from %bp-stops-p nil)))
    t))

(defun %bp-hit (bp args)
  (let ((session (%live-session)))
    (when (and session (not *in-stop*)
               (not (eq (dotcl:current-thread) (server-thread *server*))))
      (let* ((thread (dotcl:current-thread))
             (top (%make-frame :name (prin1-to-string (bp-symbol bp))
                               :args args
                               :locals (%parameter-bindings
                                        (ignore-errors
                                         (dotcl:function-lambda-list (bp-original bp)))
                                        args)))
             (loc (ignore-errors (dotcl:function-source-location (bp-symbol bp)))))
        (setf (frame-file top) (getf loc :file) (frame-line top) (getf loc :line)
              (frame-package top) (symbol-package (bp-symbol bp)))
        ;; The backtrace is taken only when the hit stops: a false condition
        ;; needs the top frame alone.
        (when (%bp-stops-p session (bp-spec bp) top)
          (%stop-here session
                      (make-stop :thread thread :thread-id (thread-id thread)
                                 :reason "function breakpoint" :bp bp
                                 :frames (cons top (%capture-frames)))))))))

;;; Conditions: with the "uncaught" filter on, the global *DEBUGGER-HOOK*
;;; stops the thread a condition would enter the debugger on. The thread is
;;; resumed by invoking one of the restarts it had then; continue invokes
;;; CONTINUE when there is one and otherwise declines, so the debugger (or
;;; the hook that was there before) takes the condition as it would have.

(defun %condition-text (condition)
  (or (ignore-errors (princ-to-string condition))
      (prin1-to-string (type-of condition))))

(defun %signal-hook (condition)
  (let ((session (%live-session)))
    (when (and session (not *in-stop*)
               (member "error" *exception-filters* :test #'string=)
               (not (eq (dotcl:current-thread) (server-thread *server*))))
      (let* ((thread (dotcl:current-thread))
             (stop (make-stop :thread thread :thread-id (thread-id thread)
                              :reason "exception" :condition condition :signaled t
                              :restarts (compute-restarts condition)
                              :frames (%capture-frames '("ERROR" "SIGNAL" "%SIGNAL-HOOK")))))
        (%stop-here session stop)))))

(defun %debugger-hook (condition hook)
  (declare (ignore hook))
  (let ((session (%live-session)))
    (when (and session (not *in-stop*)
               (member "uncaught" *exception-filters* :test #'string=)
               (not (eq (dotcl:current-thread) (server-thread *server*))))
      (let* ((thread (dotcl:current-thread))
             (stop (make-stop :thread thread :thread-id (thread-id thread)
                              :reason "exception" :condition condition
                              :restarts (compute-restarts condition)
                              :frames (%capture-frames '("INVOKE-DEBUGGER")))))
        (%stop-here session stop)
        (let ((r (find-restart 'continue condition)))
          (when r (invoke-restart r))))))
  (let ((previous *previous-debugger-hook*))
    (when previous (funcall previous condition previous))))

(defun %set-exception-filters (filters)
  (dotcl-thread:with-lock-held (*state-lock*)
    (setf *exception-filters* filters)
    (cond ((and filters (not *hook-installed*))
           (setf *previous-debugger-hook* (dotcl:symbol-global-value '*debugger-hook*)
                 (dotcl:symbol-global-value '*debugger-hook*) #'%debugger-hook
                 *hook-installed* t))
          ((and (null filters) *hook-installed*)
           (when (eq (dotcl:symbol-global-value '*debugger-hook*) #'%debugger-hook)
             (setf (dotcl:symbol-global-value '*debugger-hook*) *previous-debugger-hook*))
           (setf *previous-debugger-hook* nil *hook-installed* nil)))
    (cond ((and (member "error" filters :test #'string=) (not *signal-hook-installed*))
           (setf *previous-break-on-signals* (dotcl:symbol-global-value '*break-on-signals*)
                 (dotcl:symbol-global-value 'dotcl:*break-on-signals-hook*) #'%signal-hook
                 (dotcl:symbol-global-value '*break-on-signals*) 'error
                 *signal-hook-installed* t))
          ((and (not (member "error" filters :test #'string=)) *signal-hook-installed*)
           (setf (dotcl:symbol-global-value 'dotcl:*break-on-signals-hook*) nil
                 (dotcl:symbol-global-value '*break-on-signals*) *previous-break-on-signals*
                 *previous-break-on-signals* nil
                 *signal-hook-installed* nil)))))

(defun %stop-here (session stop)
  (dotcl-thread:with-lock-held (*state-lock*)
    (push stop *stops*)
    (dolist (f (stop-frames stop))
      (setf (gethash (frame-id f) *frames*) (cons stop f))))
  (%log-stop stop)
  ;; VS Code does not focus a stopped thread it has not been told about.
  (ignore-errors (%announce-threads session))
  (%event session "stopped"
          (list* :obj "reason" (stop-reason stop)
                 "threadId" (stop-thread-id stop)
                 "allThreadsStopped" :false
                 (append
                  (when (stop-bp stop)
                    (list "hitBreakpointIds"
                          (vector (if (bp-p (stop-bp stop))
                                      (bp-id (stop-bp stop))
                                      (line-bp-id (stop-bp stop))))))
                  (when (stop-condition stop)
                    (list "description" (%condition-text (stop-condition stop))
                          "text" (prin1-to-string (type-of (stop-condition stop))))))))
  (unwind-protect
       (loop
         (let ((command nil) (*in-stop* t))
           (dotcl-thread:with-lock-held ((stop-lock stop))
             (loop until (or (stop-queue stop) (not (session-open session)))
                   do (dotcl-thread:condition-wait (stop-cv stop) (stop-lock stop)
                                                   :timeout 1))
             (setf command (if (session-open session) (pop (stop-queue stop)) :continue)))
           (if (eq command :continue)
               (return)
               (funcall command))))
    (dotcl-thread:with-lock-held (*state-lock*)
      (setf *stops* (remove stop *stops*))
      (dolist (f (stop-frames stop))
        (remhash (frame-id f) *frames*)))))

(defun %resume (stop command)
  "Post COMMAND, which resumes STOP's thread, and forget the stop now: after the
response the client takes the thread to be running."
  (dotcl-thread:with-lock-held (*state-lock*)
    (setf *stops* (remove stop *stops*))
    (dolist (f (stop-frames stop))
      (remhash (frame-id f) *frames*)))
  (%post stop command))

(defun %post (stop command)
  (dotcl-thread:with-lock-held ((stop-lock stop))
    (setf (stop-queue stop) (append (stop-queue stop) (list command)))
    (dotcl-thread:condition-notify (stop-cv stop))))

(defun %call-in-stop (stop fn &key (timeout 30))
  "Run FN on the stopped thread and return its values as a list."
  (let ((sem (dotcl-thread:make-semaphore))
        (result nil))
    (%post stop (lambda ()
                  (setf result (multiple-value-list
                                (handler-case (cons :ok (multiple-value-list (funcall fn)))
                                  (error (e) (list :error (princ-to-string e))))))
                  (dotcl-thread:signal-semaphore sem)))
    (if (dotcl-thread:wait-on-semaphore sem :timeout timeout)
        (car result)
        (list :error "timed out waiting for the stopped thread"))))

(defun %on-redefine (symbol definition)
  (let ((bp (dotcl-thread:with-lock-held (*state-lock*)
              (find symbol *breakpoints* :key #'bp-symbol))))
    (when (and bp (functionp definition) (not (eq definition (bp-wrapper bp))))
      (setf (bp-original bp) definition)
      (setf (fdefinition symbol) (bp-wrapper bp)))))

(defun %install (bp)
  (let ((sym (bp-symbol bp)))
    (setf (bp-saved-inlinep bp) (list (dotcl:global-notinline-p sym)
                                      (dotcl:global-inline-p sym))
          (bp-wrapper bp) (lambda (&rest args)
                            (%bp-hit bp args)
                            (apply (bp-original bp) args)))
    (proclaim `(notinline ,sym))
    (setf (fdefinition sym) (bp-wrapper bp))
    (dotcl:watch-fdefinition sym #'%on-redefine)))

(defun %uninstall (bp)
  (let ((sym (bp-symbol bp)))
    (dotcl:watch-fdefinition sym nil)
    (when (and (fboundp sym) (eq (fdefinition sym) (bp-wrapper bp)))
      (setf (fdefinition sym) (bp-original bp)))
    (apply #'dotcl::%set-proclaimed-inlinep sym (bp-saved-inlinep bp))))

(defun %recompile-from-source (bp)
  "Define BP's function again from the DEFUN of the file it was loaded from (the file and line the
definition was recorded with), so that its calls to itself go through the breakpoint. A function loaded
from a FASL or from a file has no lambda expression to compile again, but it does have that location.
NIL when done, else a message for the client. The file's DEFUN must have the lambda list of the loaded
function: a file edited after the load is not silently put in its place."
  (let* ((sym (bp-symbol bp))
         (loc (ignore-errors (dotcl:function-source-location sym)))
         (path (getf loc :file))
         (line (getf loc :line))
         (default "calls the function makes to itself do not stop until it is defined again"))
    (cond ((not (find :dotcl-emit *features*)) default)
          ((not (and path line (ignore-errors (probe-file path)))) default)
          (t
           (let* ((toplevels (ignore-errors (%read-toplevel-forms path)))
                  (tl (find-if (lambda (tl)
                                 (let ((f (toplevel-form tl)))
                                   (and (consp f) (member (first f) '(defun cl:defun))
                                        (eq (second f) sym)
                                        (<= (toplevel-start tl) line (toplevel-end tl)))))
                               toplevels)))
             (cond
               ((null tl) default)
               ((not (equal (mapcar #'princ-to-string
                                    (ignore-errors (dotcl:function-lambda-list (bp-original bp))))
                            (mapcar #'princ-to-string (third (toplevel-form tl)))))
                (format nil "the DEFUN of ~A in ~A has another lambda list than the loaded function (the file changed after it was loaded?); ~A"
                        sym (file-namestring path) default))
               (t
                (handler-case
                    (let ((*package* (toplevel-package tl))
                          (form (toplevel-form tl)))
                      (dotcl:record-definition-sources form path (toplevel-start tl))
                      (funcall (compile nil `(lambda () ,form)))
                      nil)
                  (error (e)
                    (format nil "recompiling ~A from ~A failed (~A); ~A"
                            sym (file-namestring path) e default))))))))))

(defun %recompile-self-calls (bp)
  "Compile BP's function again, so that the calls it makes to itself go through the
breakpoint: from its lambda expression when one is known, else from the DEFUN in the file it was loaded
from. NIL when done, else a message for the client."
  (multiple-value-bind (expression closure-p)
      (ignore-errors (function-lambda-expression (bp-original bp)))
    (if (and (consp expression) (eq (first expression) 'lambda) (not closure-p))
        (handler-case (progn (compile (bp-symbol bp) expression) nil)
          (error (e) (format nil "recompiling failed (~A); calls the function makes to itself do not stop until it is defined again" e)))
        (%recompile-from-source bp))))

(defun %read-name (name package)
  (let ((*package* package) (*read-eval* nil))
    (let ((sym (ignore-errors (read-from-string name))))
      (and (symbolp sym) sym))))

(defun set-function-breakpoints (sources package)
  "Replace the installed function breakpoints with SOURCES, DAP
FunctionBreakpoint objects. Returns a list of (verified-p id message), one per
breakpoint."
  (mapc #'%uninstall (dotcl-thread:with-lock-held (*state-lock*)
                       (shiftf *breakpoints* '())))
  (loop for source in sources
        for name = (jget source "name")
        collect (multiple-value-bind (spec why) (%make-hit-spec source)
                 (let ((sym (%read-name name package)))
                  (if (and (not why) sym (fboundp sym) (not (macro-function sym))
                           (not (special-operator-p sym))
                           (not (typep (fdefinition sym) 'generic-function))
                           (not (find sym *breakpoints* :key #'bp-symbol)))
                      (let ((bp (make-bp :id (%new-id) :name name :symbol sym
                                         :original (fdefinition sym) :spec spec)))
                        (dotcl-thread:with-lock-held (*state-lock*)
                          (push bp *breakpoints*))
                        (%install bp)
                        (list t (bp-id bp)
                              (and (member sym (ignore-errors (dotcl:who-calls sym)))
                                   (%recompile-self-calls bp))))
                      (list nil (%new-id)
                            (cond (why why)
                                  ((and sym (fboundp sym)
                                        (typep (fdefinition sym) 'generic-function))
                                   (format nil "~A is a generic function" name))
                                  (t (format nil "no function named ~A" name)))))))))

(defun %clear-breakpoints ()
  (mapc #'%uninstall (dotcl-thread:with-lock-held (*state-lock*)
                       (shiftf *breakpoints* '())))
  (%clear-line-breakpoints)
  (%unwrap-file-functions)
  (%set-exception-filters '()))

(defun stopped-threads ()
  "The threads stopped at a breakpoint now."
  (dotcl-thread:with-lock-held (*state-lock*)
    (mapcar #'stop-thread *stops*)))

;;; Line breakpoints: the DEFUN around the line is read again from the file,
;;; with the position of every list it contains, and compiled again with
;;; DOTCL:*EMIT-FORM-PREFIX* putting a call in front of the outermost form the
;;; compiler meets on that line. Clearing them puts the definition that was
;;; there back. A DEFMETHOD is compiled the same way and its method replaces
;;; the one the file defined; the other methods of the generic function stay.
;;; LOAD and COMPILE-FILE are wrapped while line breakpoints exist, so that a
;;; definition replaced by loading the file again is instrumented again.

(defstruct line-bp id path line verified message spec)

(defstruct instrumented kind symbol original definition generic bps)

(defvar *line-bps* (make-hash-table :test 'equal)
  "path -> (line-bps . instrumented definitions)")

(defun %line-starts (text)
  (let ((starts (list 0)))
    (loop for i from 0 below (length text)
          when (char= (char text i) #\Newline) do (push (1+ i) starts))
    (coerce (nreverse starts) 'vector)))

(defun %line-of (starts pos)
  "The 1-based line of character position POS."
  (let ((lo 0) (hi (1- (length starts))))
    (loop while (< lo hi)
          do (let ((mid (ceiling (+ lo hi) 2)))
               (if (<= (aref starts mid) pos) (setf lo mid) (setf hi (1- mid)))))
    (1+ lo)))

(defstruct toplevel form start end package lines parents)

(defun %read-toplevel-forms (path)
  "The top-level forms of the file at PATH, each with the line of every list
in it and each list's enclosing list. IN-PACKAGE forms are followed."
  (let* ((text (with-open-file (in path :external-format :utf-8)
                 (let ((out (make-string-output-stream)))
                   (loop for line = (read-line in nil) while line
                         do (write-line line out))
                   (get-output-stream-string out))))
         (starts (%line-starts text))
         (lines (make-hash-table :test 'eq))
         (open-paren (get-macro-character #\( (copy-readtable nil)))
         (readtable (copy-readtable))
         (*package* (find-package "CL-USER"))
         (*read-eval* nil)
         (forms '()))
    (set-macro-character #\( (lambda (stream char)
                               (let* ((pos (1- (file-position stream)))
                                      (form (funcall open-paren stream char)))
                                 (when (consp form)
                                   (setf (gethash form lines) (%line-of starts pos)))
                                 form))
                         nil readtable)
    (with-input-from-string (in text)
      (loop
        (let* ((*readtable* readtable)
               (form (read in nil in)))
          (when (eq form in) (return))
          (when (consp form)
            (let ((parents (make-hash-table :test 'eq)))
              (labels ((walk (x)
                         (loop for tail on x
                               for e = (car tail)
                               when (and (consp e) (gethash e lines) (not (gethash e parents)))
                                 do (setf (gethash e parents) x) (walk e)
                               while (consp (cdr tail)))))
                (walk form))
              (push (make-toplevel :form form :start (gethash form lines)
                                   :end (%line-of starts (max 0 (1- (file-position in))))
                                   :package *package* :lines lines :parents parents)
                    forms))
            (when (and (eq (first form) 'in-package) (find-package (second form)))
              (setf *package* (find-package (second form))))))))
    (nreverse forms)))

(defun %current-definition (symbol)
  "SYMBOL's definition under a function breakpoint's wrapper, if it has one."
  (let ((bp (dotcl-thread:with-lock-held (*state-lock*)
              (find symbol *breakpoints* :key #'bp-symbol))))
    (if bp (bp-original bp) (fdefinition symbol))))

(defun %set-current-definition (symbol definition)
  (let ((bp (dotcl-thread:with-lock-held (*state-lock*)
              (find symbol *breakpoints* :key #'bp-symbol))))
    (if bp
        (setf (bp-original bp) definition)
        (setf (fdefinition symbol) definition))))

(defun %instrumented-method (i)
  (let ((new (instrumented-definition i)))
    (find-method (instrumented-generic i) (method-qualifiers new)
                 (method-specializers new) nil)))

(defun %instrumented-stale-p (i)
  "True when the definition I put in was replaced since."
  (let ((sym (instrumented-symbol i)))
    (case (instrumented-kind i)
      (:method (not (eq (%instrumented-method i) (instrumented-definition i))))
      (:macro (not (eq (macro-function sym) (instrumented-definition i))))
      (t (not (and (fboundp sym)
                   (eq (%current-definition sym) (instrumented-definition i))))))))

(defun %restore-instrumented (instrumented)
  (dolist (i instrumented)
    (unless (%instrumented-stale-p i)
      (case (instrumented-kind i)
        (:method
         (let ((generic (instrumented-generic i)))
           (remove-method generic (instrumented-definition i))
           (add-method generic (instrumented-original i))))
        (:macro (setf (macro-function (instrumented-symbol i)) (instrumented-original i)))
        (t (%set-current-definition (instrumented-symbol i) (instrumented-original i)))))))

(defun %clear-line-breakpoints ()
  (let ((entries (dotcl-thread:with-lock-held (*state-lock*)
                   (prog1 (loop for v being the hash-values of *line-bps* collect v)
                     (clrhash *line-bps*)))))
    (dolist (e entries) (%restore-instrumented (cdr e)))))

(defun %find-line-bp (id)
  (dotcl-thread:with-lock-held (*state-lock*)
    (loop for (bps) being the hash-values of *line-bps*
          do (let ((b (find id bps :key #'line-bp-id)))
               (when b (return b))))))

(defun %line-hit (id)
  (let ((session (%live-session))
        (lbp (%find-line-bp id)))
    (when (and session lbp (not *in-stop*)
               (not (eq (dotcl:current-thread) (server-thread *server*))))
      (let* ((thread (dotcl:current-thread))
             (frames (%capture-frames))
             (stop (make-stop :thread thread :thread-id (thread-id thread)
                              :reason "breakpoint" :bp lbp :frames frames)))
        (when frames
          (setf (frame-file (first frames)) (line-bp-path lbp)
                (frame-line (first frames)) (line-bp-line lbp)))
        (when (%bp-stops-p session (line-bp-spec lbp) (first frames))
          (%set-step thread nil)
          (%stop-here session stop))))))

(defun %method-name-p (name)
  (or (and name (symbolp name))
      (and (consp name) (eq (first name) 'setf) (symbolp (second name)))))

(defun %body-start (form)
  "The tail of the definition FORM (a DEFUN, DEFMACRO or DEFMETHOD) after its
lambda list, declarations and documentation, or NIL when the shape is unknown."
  (let ((tail (cddr form)))
    (when (member (first form) '(defmethod cl:defmethod))
      (loop while (and tail (not (listp (car tail)))) do (pop tail)))
    (pop tail)
    tail))

(defun %with-step-return (form path)
  "FORM with a call to %STEP-RETURN after its body, so that stepping out of the
definition stops in its caller."
  (let* ((head (cddr form))
         (tail (%body-start form)))
    (loop while (and (cdr tail)
                     (or (stringp (car tail))
                         (and (consp (car tail)) (eq (caar tail) 'declare))))
          do (pop tail))
    (if (null tail)
        form
        (let ((n (- (length head) (length tail))))
          (append (subseq form 0 (+ 2 n))
                  (list `(multiple-value-prog1 (progn ,@tail) (%step-return ,path))))))))

(defun %instrument (toplevel bps path)
  "Compile TOPLEVEL's DEFUN or DEFMETHOD again with a stop in front of the
outermost form starting on each of BPS' lines. Marks the BPS verified when
their line got one, and returns an INSTRUMENTED, or NIL when nothing was
compiled."
  (let* ((form (toplevel-form toplevel))
         (sym (second form))
         (lines (toplevel-lines toplevel))
         (parents (toplevel-parents toplevel))
         (asked (make-hash-table :test 'eq))
         (hit-lines '())
         (methodp (member (first form) '(defmethod cl:defmethod)))
         (macrop (member (first form) '(defmacro cl:defmacro)))
         (generic nil)
         (methods-before nil))
    (flet ((give-up (message)
             (dolist (b bps) (setf (line-bp-message b) message))
             (return-from %instrument nil)))
      (unless (and (or (member (first form) '(defun cl:defun)) methodp macrop)
                   (if methodp (%method-name-p sym) (symbolp sym)))
        (give-up "only lines inside a DEFUN, DEFMACRO or DEFMETHOD can have a breakpoint"))
      (unless (find :dotcl-emit *features*)
        (give-up "this build does not compile code, so it cannot place line breakpoints"))
      (unless (if macrop (macro-function sym) (fboundp sym))
        (give-up (format nil "~S is not defined; load the file first" sym)))
      (when methodp
        (setf generic (fdefinition sym))
        (unless (typep generic 'generic-function)
          (give-up (format nil "~S is not a generic function" sym)))
        (setf methods-before (copy-list (generic-function-methods generic))))
      (let ((original (cond (methodp nil)
                            (macrop (macro-function sym))
                            (t (%current-definition sym))))
            (new-method nil)
            (old-method nil))
        (flet ((prefix (f)
                 (let ((line (gethash f lines)))
                   (when (and line (not (eq f form))
                              (loop for p = (gethash f parents) then (gethash p parents)
                                    while p
                                    never (and (eql (gethash p lines) line) (gethash p asked))))
                     (let ((b (find line bps :key #'line-bp-line)))
                       (setf (gethash f asked) t)
                       (if b
                           (progn (pushnew line hit-lines)
                                  `(%line-hit ,(line-bp-id b)))
                           `(%step-point ,path ,line)))))))
          (handler-case
              (let ((*package* (toplevel-package toplevel))
                    (dotcl:*emit-form-prefix* #'prefix)
                    (dotcl:*emit-frame-locals* t))
                (dotcl:record-definition-sources form path (toplevel-start toplevel))
                (funcall (compile nil `(lambda () ,(%with-step-return form path)))))
            (error (e)
              (give-up (format nil "compiling the definition again failed: ~A" e)))))
        (when methodp
          (let ((after (generic-function-methods generic)))
            (setf new-method (find-if-not (lambda (m) (member m methods-before)) after)
                  old-method (find-if-not (lambda (m) (member m after)) methods-before))
            (unless new-method
              (give-up "compiling the method again defined nothing"))
            (unless old-method
              (remove-method generic new-method)
              (give-up "the method is not defined; load the file first"))))
        (dolist (b bps)
          (if (member (line-bp-line b) hit-lines)
              (setf (line-bp-verified b) t)
              (setf (line-bp-message b) "no form starts on this line")))
        (cond
          (macrop
           (make-instrumented :kind :macro :symbol sym :bps bps :original original
                              :definition (macro-function sym)))
          (methodp
            (make-instrumented :kind :method :symbol sym :generic generic :bps bps
                               :original old-method :definition new-method))
          (t
            (make-instrumented :kind :function :symbol sym :bps bps :original original
                               :definition (%current-definition sym))))))))

(defun %place-line-breakpoints (path bps)
  "Instrument the definitions in the file at PATH that BPS fall in. Returns
the INSTRUMENTED list; each of BPS gets a verdict."
  (let ((instrumented '())
        (toplevels (handler-case (%read-toplevel-forms path)
                     (error (e)
                       (dolist (b bps)
                         (setf (line-bp-message b) (format nil "reading the file failed: ~A" e)))
                       nil))))
    (dolist (tl toplevels)
      (let ((mine (remove-if-not (lambda (b) (<= (toplevel-start tl) (line-bp-line b)
                                                 (toplevel-end tl)))
                                 bps)))
        (when mine
          (let ((i (%instrument tl mine path)))
            (when i (push i instrumented))))))
    (dolist (b bps)
      (unless (or (line-bp-verified b) (line-bp-message b))
        (setf (line-bp-message b) "the line is outside every top-level form")))
    instrumented))

(defvar *line-lock* (dotcl-thread:make-lock "dap-line-breakpoints"))

(defun set-line-breakpoints (path sources)
  "Replace the line breakpoints in the file at PATH with SOURCES, DAP
SourceBreakpoint objects. Returns the LINE-BP structures, one per source."
  (dotcl-thread:with-lock-held (*line-lock*)
    (let ((old (dotcl-thread:with-lock-held (*state-lock*)
                 (prog1 (gethash path *line-bps*) (remhash path *line-bps*)))))
      (%restore-instrumented (cdr old)))
    (let* ((all (loop for source in sources
                      collect (multiple-value-bind (spec why) (%make-hit-spec source)
                                (make-line-bp :id (%new-id) :path path :line (jget source "line")
                                              :spec spec :message why))))
           (bps (remove-if #'line-bp-message all))
           (instrumented (when bps
                           (when (find :dotcl-emit *features*) (%wrap-file-functions))
                           (%place-line-breakpoints path bps))))
      (dotcl-thread:with-lock-held (*state-lock*)
        (setf (gethash path *line-bps*) (cons bps instrumented)))
      all)))

;;; Loading a file again replaces its definitions, and with them the
;;; instrumented ones. LOAD and COMPILE-FILE are wrapped while line
;;; breakpoints exist; afterwards each file with a stale one, or with a
;;; breakpoint waiting for its definition, is placed again and the client is
;;; told how the breakpoints came out.

(defvar *file-wrappers* '() "(name original . wrapper) of the functions wrapped.")
(defvar *replacing* nil "True while breakpoints are being placed again.")

(defun %wrap-file-functions ()
  (dolist (name '(load compile-file))
    (unless (assoc name *file-wrappers*)
      (let* ((original (fdefinition name))
             (wrapper (lambda (&rest args)
                        (unwind-protect (apply original args)
                          (ignore-errors (%replace-line-breakpoints))))))
        (dotcl:without-package-locks (setf (fdefinition name) wrapper))
        (push (list* name original wrapper) *file-wrappers*)))))

(defun %unwrap-file-functions ()
  (loop for entry = (pop *file-wrappers*) while entry
        do (destructuring-bind (name original . wrapper) entry
             (dotcl:without-package-locks
               (when (eq (fdefinition name) wrapper)
                 (setf (fdefinition name) original))))))

(defun %waiting-p (bp)
  (and (not (line-bp-verified bp))
       (line-bp-message bp)
       (search "load the file first" (line-bp-message bp))))

(defun %breakpoint-event (session bp)
  (%event session "breakpoint"
          (list :obj "reason" "changed"
                "breakpoint" (list :obj "id" (line-bp-id bp)
                                   "verified" (if (line-bp-verified bp) t :false)
                                   "line" (line-bp-line bp)
                                   "message" (line-bp-message bp)))))

(defun %replace-line-breakpoints ()
  (let ((session (%live-session)))
    (when (and session (not *replacing*) (find :dotcl-emit *features*)
               (plusp (hash-table-count *line-bps*)))
      (let ((*replacing* t))
        (dotcl-thread:with-lock-held (*line-lock*)
          (dolist (path (dotcl-thread:with-lock-held (*state-lock*)
                          (loop for k being the hash-keys of *line-bps* collect k)))
            (let ((entry (dotcl-thread:with-lock-held (*state-lock*)
                           (gethash path *line-bps*))))
              (when entry
                (destructuring-bind (bps . instrumented) entry
                  (when (or (some #'%instrumented-stale-p instrumented)
                            (some #'%waiting-p bps))
                    (let ((before (mapcar (lambda (b) (cons (line-bp-verified b)
                                                            (line-bp-message b)))
                                          bps)))
                      (%restore-instrumented instrumented)
                      (dolist (b bps)
                        (setf (line-bp-verified b) nil (line-bp-message b) nil))
                      (let ((new (%place-line-breakpoints path bps)))
                        (dotcl-thread:with-lock-held (*state-lock*)
                          (setf (gethash path *line-bps*) (cons bps new))))
                      (loop for b in bps
                            for (verified . message) in before
                            unless (and (eq verified (line-bp-verified b))
                                        (equal message (line-bp-message b)))
                              do (%breakpoint-event session b)))))))))))))

;;; Stepping: every line of a DEFUN compiled for a line breakpoint also gets a
;;; step point, which stops only a thread that is stepping. next stops at the
;;; next point no deeper than where it started, stepIn at the next point
;;; anywhere, stepOut at the next point less deep.

(defvar *steps* (make-hash-table :test 'eq) "thread -> (mode . depth)")
(defvar *stepping* nil "True while some thread is stepping.")

(defun %set-step (thread step)
  (dotcl-thread:with-lock-held (*state-lock*)
    (if step
        (setf (gethash thread *steps*) step)
        (remhash thread *steps*))
    (setf *stepping* (plusp (hash-table-count *steps*)))))

(defun %step-point (path line)
  (when *stepping*
    (let* ((thread (dotcl:current-thread))
           (step (dotcl-thread:with-lock-held (*state-lock*) (gethash thread *steps*)))
           (session (%live-session)))
      (when (and step session (not *in-stop*))
        (let ((frames (%capture-frames)))
          (when (ecase (car step)
                  (:next (<= (length frames) (cdr step)))
                  (:in t)
                  (:out (< (length frames) (cdr step))))
            (%set-step thread nil)
            (when frames
              (setf (frame-file (first frames)) path
                    (frame-line (first frames)) line))
            (%stop-here session (make-stop :thread thread :thread-id (thread-id thread)
                                           :reason "step" :frames frames))))))))

(defun %step-return (path)
  "Called as an instrumented definition returns. A thread that is stepping and
has just left the function it was stepping in stops in the caller, which may be
code that has no step points of its own."
  (when *stepping*
    (let* ((thread (dotcl:current-thread))
           (step (dotcl-thread:with-lock-held (*state-lock*) (gethash thread *steps*)))
           (session (%live-session)))
      (when (and step session (not *in-stop*))
        (let ((frames (rest (%capture-frames))))
          (when (and frames (< (length frames) (cdr step)))
            (%set-step thread nil)
            (setf (frame-file (first frames)) (or (frame-file (first frames)) path))
            (%stop-here session (make-stop :thread thread :thread-id (thread-id thread)
                                           :reason "step" :frames frames))))))))

;;; Requests.

(defun %find-stop (thread-id)
  (dotcl-thread:with-lock-held (*state-lock*)
    (find thread-id *stops* :key #'stop-thread-id)))

(defun %frame (frame-id)
  (dotcl-thread:with-lock-held (*state-lock*)
    (gethash frame-id *frames*)))

(defun %var-ref (bindings)
  (if bindings
      (let ((id (%new-id)))
        (dotcl-thread:with-lock-held (*state-lock*)
          (setf (gethash id *var-refs*) bindings))
        id)
      0))

(defun %binding-name (b)
  (let ((n (car b)))
    (if (stringp n) n (prin1-to-string n))))

(defun %frame-bindings (frame package)
  "The frame's variables as (symbol . value), for binding around an evaluate."
  (loop for (name . value) in (frame-locals frame)
        for sym = (if (symbolp name) name
                      (let ((s (%read-name name package))) s))
        when (and sym (symbolp sym) (not (constantp sym)) (not (keywordp sym)))
          collect (cons sym value)))

;;; Completions for the Debug Console: the symbol token that ends at the cursor, completed against the
;;; frame's variables and the symbols the session's package can see, or against the symbols of the package
;;; (or the keywords) the token names.

(defun %completion-token (text column)
  "(values token start end): the symbol token of TEXT that ends at the cursor, COLUMN being 1-based."
  (let* ((end (min (max 0 (1- (or column (1+ (length text))))) (length text)))
         (start end))
    (loop while (and (> start 0)
                     (not (find (char text (1- start)) '(#\Space #\Tab #\Newline #\Return #\( #\) #\' #\` #\, #\" #\;))))
          do (decf start))
    (values (subseq text start end) start end)))

(defun %completion-items (text column frame package)
  "DAP CompletionItem objects (as plists for the JSON writer) for the cursor at COLUMN of TEXT."
  (multiple-value-bind (token start end) (%completion-token text column)
    (let* ((colon (position #\: token))
           (double (and colon (< (1+ colon) (length token)) (char= (char token (1+ colon)) #\:)))
           (pkg-name (and colon (plusp colon) (subseq token 0 colon)))
           (name-start (if colon (+ colon (if double 2 1)) 0))
           (typed (subseq token name-start))
           (target (cond ((null colon) package)
                         ((zerop colon) (find-package "KEYWORD"))
                         (t (find-package (string-upcase pkg-name)))))
           (lowercase (notany #'upper-case-p typed))
           (seen (make-hash-table :test 'equal))
           (items '()))
      (flet ((consider (sym)
               (let ((name (symbol-name sym)))
                 (when (and (>= (length name) (length typed))
                            (string-equal typed name :end2 (length typed))
                            (not (gethash name seen)))
                   (setf (gethash name seen) t)
                   (let ((shown (if lowercase (string-downcase name) name)))
                     (push (list shown
                                 (concatenate 'string (subseq token 0 name-start) shown)
                                 (cond ((keywordp sym) "keyword") ((fboundp sym) "function") ((boundp sym) "variable") (t "text")))
                           items))))))
        (when (and (null colon) frame (plusp (length typed)))
          (dolist (b (frame-locals frame))
            (let ((n (%binding-name b)))
              (when (and (>= (length n) (length typed)) (string-equal typed n :end2 (length typed))
                         (not (gethash (string-upcase n) seen)))
                (setf (gethash (string-upcase n) seen) t)
                (push (list (if lowercase (string-downcase n) n)
                            (if lowercase (string-downcase n) n) "variable")
                      items)))))
        (when (and target (or (plusp (length typed)) colon))
          (cond ((and colon (not double) (plusp colon))
                 (do-external-symbols (sym target) (consider sym)))
                (t (do-symbols (sym target) (consider sym))))))
      (map 'vector
           (lambda (i)
             (list :obj "label" (first i) "text" (second i) "type" (third i)
                   "start" start "length" (- end start)))
           (let ((sorted (sort items #'string< :key #'first)))
             (subseq sorted 0 (min 200 (length sorted))))))))

(defun %eval-in-frame (expression frame package)
  (let* ((*package* package)
         (form (let ((*read-eval* nil)) (read-from-string expression)))
         (bindings (and frame (%frame-bindings frame package))))
    (eval (if bindings
              `(let ,(loop for (s . v) in bindings collect `(,s ',v))
                 (declare (ignorable ,@(mapcar #'car bindings)))
                 ,form)
              form))))

(defun %print (x)
  (let ((*print-length* 50) (*print-level* 5))
    (prin1-to-string x)))

(defun %children (value)
  "Child variables shown under VALUE, as (name . value)."
  (cond ((consp value)
         (loop for tail on value for i from 0 below 100
               collect (cons (format nil "~D" i) (car tail))
               unless (listp (cdr tail))
                 collect (cons "." (cdr tail)) and do (loop-finish)))
        ((and (vectorp value) (not (stringp value)))
         (loop for e across value for i from 0 below 100
               collect (cons (format nil "~D" i) e)))))

(defun %restart-list (stop)
  (loop for r in (stop-restarts stop)
        for i from 0
        collect (list :obj "index" i
                      "name" (prin1-to-string (restart-name r))
                      "description" (or (ignore-errors (princ-to-string r)) ""))))

(defun %invoke-restart (session stop index expressions)
  "Resume STOP's thread through its restart number INDEX, with the values of
EXPRESSIONS (strings, evaluated on that thread) as the restart's arguments.
Returns NIL, or a message saying why not."
  (let ((restart (and (integerp index) (>= index 0) (nth index (stop-restarts stop))))
        (top (first (stop-frames stop)))
        (package (%frame-package (first (stop-frames stop)) (session-package session))))
    (if (null restart)
        (format nil "no restart ~A" index)
        (let ((args (if expressions
                        (%call-in-stop stop (lambda ()
                                              (mapcar (lambda (e) (%eval-in-frame e top package))
                                                      expressions)))
                        (list :ok nil))))
          (if (eq (car args) :ok)
              (progn
                (%resume stop (lambda () (apply #'invoke-restart restart (cadr args))))
                (%event session "continued" (list :obj "threadId" (stop-thread-id stop)
                                                  "allThreadsContinued" :false))
                nil)
              (cadr args))))))

(defun %split-expressions (text &optional (start 0))
  "The expressions in TEXT from START on, each as its own string."
  (let ((*read-suppress* t) (pos start))
    (loop while (position-if-not (lambda (c) (member c '(#\Space #\Tab #\Newline))) text
                                 :start pos)
          collect (let ((next (nth-value 1 (read-from-string text t nil :start pos))))
                    (prog1 (string-trim '(#\Space #\Tab #\Newline) (subseq text pos next))
                      (setf pos next))))))

(defun %restart-command (expression)
  "For an evaluate of \":restarts\" or \":restart N expr...\", the list
(:restarts) or (:restart N expr-string...); else NIL."
  (let ((text (string-trim " " expression)))
    (when (and (> (length text) 8) (string-equal ":restart" text :end2 8))
      (let ((*read-eval* nil) (*package* (find-package "KEYWORD")))
        (multiple-value-bind (head pos) (read-from-string text)
          (case head
            (:restarts (list :restarts))
            (:restart
             (multiple-value-bind (n pos) (read-from-string text nil nil :start pos)
               (list* :restart n (%split-expressions text pos))))))))))

(defun %stop-for-evaluate (args)
  "The stop an evaluate without a frame acts on: the one stopped on a condition
when there is exactly one."
  (let ((entry (and (jget args "frameId") (%frame (jget args "frameId")))))
    (if entry
        (car entry)
        (let ((stops (dotcl-thread:with-lock-held (*state-lock*)
                       (remove-if-not #'stop-condition *stops*))))
          (and (= (length stops) 1) (first stops))))))

;;; Editor commands: Lisp code sent from an editor runs on a thread of its own
;;; (a breakpoint or an error in it stops only that thread), and shows itself
;;; on the console of the REPL as if typed there.

(defun %token-equal (a b)
  "True when the strings A and B are equal, compared in time that does not depend on where they differ."
  (and (stringp a) (stringp b)
       (let ((diff (logxor (length a) (length b))))
         (dotimes (i (min (length a) (length b)))
           (setf diff (logior diff (logxor (char-code (char a i)) (char-code (char b i))))))
         (zerop diff))))

(defun %package-label (package)
  "The shortest of PACKAGE's name and nicknames: the prompt's package."
  (reduce (lambda (a b) (if (< (length b) (length a)) b a))
          (package-nicknames package) :initial-value (package-name package)))

(defun %console ()
  (or *start-output* *standard-output*))

(defun %editor-request (session request body)
  "Run BODY, a function of the console stream, on a new thread and answer REQUEST
from it: the values (strings) on success, the condition text on an error."
  (let ((n (incf (session-eval-count session))))
    (dotcl-thread:make-thread
     (lambda ()
       (let* ((out (%console))
              (result (handler-case (cons :ok (funcall body out))
                        (error (e)
                          (let ((text (%condition-text e)))
                            (ignore-errors
                             (format out "~&; Error: ~A~%" text)
                             (finish-output out))
                            (cons :error text))))))
         (ignore-errors
          (if (eq (car result) :ok)
              (%respond session request
                        :body (list :obj
                                    "result" (format nil "~{~A~^, ~}" (cdr result))
                                    "values" (coerce (cdr result) 'vector)))
              (%respond session request :success nil :message (cdr result))))))
     :name (format nil "dap-eval-~D" n))))

(defun %editor-eval (session out text package-name)
  "Read and evaluate every form of TEXT in PACKAGE-NAME (or the session's package),
showing the text, the output and the values on OUT. Returns the values of the last
form, printed. An in-package in TEXT lasts to the end of TEXT."
  (let* ((*package* (if package-name (find-package package-name) (session-package session)))
         (*standard-output* out) (*error-output* out) (*trace-output* out)
         (values '()))
    (format out "~&~A> ~A~%" (%package-label *package*) text)
    (finish-output out)
    (with-input-from-string (in text)
      (let ((eof (list nil)))
        (loop for form = (let ((*read-eval* t)) (read in nil eof))
              until (eq form eof)
              do (setf values (multiple-value-list (eval form)))
                 (dolist (v values) (format out "~&~S~%" v)))))
    (finish-output out)
    (mapcar #'%print values)))

(defun %editor-load (session out path)
  (declare (ignore session))
  (let ((*standard-output* out) (*error-output* out) (*trace-output* out))
    (format out "~&; loading ~A~%" path)
    (finish-output out)
    (let ((result (load path)))
      (format out "~&~S~%" result)
      (finish-output out)
      (list (%print result)))))

(defun handle-request (session request)
  (let ((command (jget request "command"))
        (args (jget request "arguments" '(:obj))))
    (flet ((ok (&rest body) (%respond session request :body (cons :obj body)))
           (fail (message) (%respond session request :success nil :message message)))
      (cond
        ((and (not (session-authenticated session))
              (not (member command '("initialize" "attach" "launch" "disconnect")
                           :test #'string=)))
         (fail "not authenticated: attach or launch with the token first"))
        ((and (not (session-authenticated session))
              (member command '("attach" "launch") :test #'string=)
              (not (%token-equal (jget args "token") (session-token session))))
         (%log "authentication failed")
         (fail "authentication failed")
         (%close-session session))
        ((string= command "initialize")
         (ok "supportsFunctionBreakpoints" t
             "supportsConditionalBreakpoints" t
             "supportsHitConditionalBreakpoints" t
             "supportsLogPoints" t
             "supportsSetVariable" t
            "supportsCompletionsRequest" t
            "completionTriggerCharacters" (vector ":")
            "supportsConfigurationDoneRequest" t
             "supportsSingleThreadExecutionRequests" t
             "supportsExceptionInfoRequest" t
             "exceptionBreakpointFilters"
             (vector (list :obj "filter" "uncaught"
                           "label" "Unhandled conditions"
                           "description" "Stop where a condition would enter the debugger; resume through one of its restarts."
                           "default" t)
                     (list :obj "filter" "error"
                           "label" "Signaled errors"
                           "description" "Stop where an error is signaled, even when a handler would take it; resume through one of its restarts, or continue to let the handlers run."
                           "default" :false)))
         (setf (session-client session)
               (or (jget args "clientName") (jget args "clientID")))
         (%event session "initialized"))
        ((string= command "setExceptionBreakpoints")
         (%set-exception-filters
          (remove-if-not (lambda (f) (member f '("uncaught" "error") :test #'equal))
                         (coerce (jget args "filters" #()) 'list)))
         (ok))
        ((string= command "exceptionInfo")
         (let* ((stop (%find-stop (jget args "threadId")))
                (c (and stop (stop-condition stop))))
           (if c
               (ok "exceptionId" (prin1-to-string (type-of c))
                   "description" (%condition-text c)
                   "breakMode" (if (stop-signaled stop) "always" "unhandled")
                   "details" (list :obj "typeName" (prin1-to-string (type-of c))
                                   "message" (%condition-text c)))
               (fail "the thread is not stopped on a condition"))))
        ((string= command "dotcl/restarts")
         (let ((stop (%find-stop (jget args "threadId"))))
           (if stop
               (ok "restarts" (coerce (%restart-list stop) 'vector))
               (fail "the thread is not stopped"))))
        ((string= command "dotcl/invokeRestart")
         (let* ((stop (%find-stop (jget args "threadId")))
                (why (if stop
                         (%invoke-restart session stop (jget args "index")
                                          (if (jget args "argumentText")
                                              (%split-expressions (jget args "argumentText"))
                                              (coerce (jget args "arguments" #()) 'list)))
                         "the thread is not stopped")))
           (if why (fail why) (ok))))
        ((member command '("attach" "launch") :test #'string=)
         (ok)
         (setf (session-authenticated session) t (session-attached session) t)
         (setf (session-known session) (%visible-threads))
         (%watch-threads session)
         (let ((version (lisp-implementation-version)) (pid (dotcl:getpid)))
           (%log "attached (~A)" (or (session-client session) "DAP client"))
           (%event session "output"
                   (list :obj "category" "console"
                         "output" (format nil "Attached to dotcl ~A (pid ~D)~%" version pid)))))
        ((string= command "configurationDone")
         (ok))
        ((string= command "dotcl/eval")
         (let ((text (jget args "text")) (name (jget args "package")))
           (cond ((not (stringp text)) (fail "dotcl/eval needs a string text"))
                 ((and name (not (stringp name))) (fail "package must be a string"))
                 ((and name (not (find-package name))) (fail (format nil "no package named ~A" name)))
                 (t (%editor-request session request
                                     (lambda (out) (%editor-eval session out text name)))))))
        ((string= command "dotcl/loadFile")
         (let ((path (jget args "path")))
           (cond ((not (stringp path)) (fail "dotcl/loadFile needs a string path"))
                 ((not (probe-file path)) (fail (format nil "file does not exist: ~A" path)))
                 (t (%editor-request session request
                                     (lambda (out) (%editor-load session out path)))))))
        ((string= command "setBreakpoints")
         (let ((path (jget (jget args "source" '(:obj)) "path")))
           (if (null path)
               (fail "setBreakpoints needs source.path")
               (ok "breakpoints"
                   (map 'vector (lambda (b)
                                  (list :obj "id" (line-bp-id b)
                                        "verified" (if (line-bp-verified b) t :false)
                                        "line" (line-bp-line b)
                                        "message" (line-bp-message b)))
                        (set-line-breakpoints
                         path (coerce (jget args "breakpoints" #()) 'list)))))))
        ((string= command "setFunctionBreakpoints")
         (let ((sources (coerce (jget args "breakpoints" #()) 'list)))
           (ok "breakpoints"
               (map 'vector (lambda (r)
                              (destructuring-bind (verified id message) r
                                (list :obj "id" id "verified" (if verified t :false)
                                      "message" message)))
                    (set-function-breakpoints sources (session-package session))))))
        ((string= command "threads")
         (let ((threads (%visible-threads)))
           (setf (session-known session) threads)
           (ok "threads" (map 'vector #'%thread-json threads))))
        ((string= command "stackTrace")
         (let ((stop (%find-stop (jget args "threadId"))))
           (if stop
               (let ((frames (stop-frames stop)))
                 (ok "stackFrames"
                     (map 'vector (lambda (f)
                                    (list* :obj "id" (frame-id f)
                                           "name" (format nil "(~A~{ ~A~})" (frame-name f)
                                                          (mapcar #'%print (frame-args f)))
                                           "line" (or (frame-line f) 0) "column" 0
                                           (when (frame-file f)
                                             (list "source"
                                                   (list :obj "name" (file-namestring (frame-file f))
                                                         "path" (frame-file f))))))
                          frames)
                     "totalFrames" (length frames)))
               (if (find (jget args "threadId") (%visible-threads)
                         :key #'thread-id)
                   (ok "stackFrames" #() "totalFrames" 0)
                   (fail "no such thread")))))
        ((string= command "scopes")
         (let ((entry (%frame (jget args "frameId"))))
           (if entry
               (let ((stop (car entry)))
                 (ok "scopes"
                     (coerce
                      (list*
                       (list :obj "name" "Locals"
                             "variablesReference" (let ((ref (%var-ref (frame-locals (cdr entry)))))
                                                    (when (plusp ref)
                                                      (dotcl-thread:with-lock-held (*state-lock*)
                                                        (setf (gethash ref *var-ref-frames*) entry)))
                                                    ref)
                             "expensive" :false)
                       (when (stop-condition stop)
                         (list (list :obj "name" "Condition"
                                     "variablesReference"
                                     (%var-ref (list (cons (prin1-to-string
                                                            (type-of (stop-condition stop)))
                                                           (stop-condition stop))))
                                     "expensive" :false)
                               (list :obj "name" "Restarts"
                                     "variablesReference"
                                     (%var-ref (loop for r in (stop-restarts stop)
                                                     for i from 0
                                                     collect (cons (format nil "~D: ~S" i
                                                                           (restart-name r))
                                                                   r)))
                                     "expensive" :false))))
                      'vector)))
               (fail "no such frame"))))
        ((string= command "completions")
         (let* ((entry (and (jget args "frameId") (%frame (jget args "frameId"))))
                (items (%completion-items (or (jget args "text") "") (jget args "column")
                                          (and entry (cdr entry))
                                          (%frame-package (and entry (cdr entry)) (session-package session)))))
           (ok "targets" items)))
        ((string= command "setVariable")
         (let* ((ref (jget args "variablesReference"))
                (name (jget args "name"))
                (expression (jget args "value"))
                (entry (dotcl-thread:with-lock-held (*state-lock*)
                         (gethash ref *var-ref-frames*)))
                (binding (and entry
                              (find name (dotcl-thread:with-lock-held (*state-lock*)
                                           (gethash ref *var-refs*))
                                    :key #'%binding-name :test #'equal))))
           (cond ((null entry) (fail "only the variables of a frame's Locals can be set"))
                 ((not (%frame (frame-id (cdr entry))))
                  (fail "the frame is no longer valid (its thread has resumed)"))
                 ((null binding) (fail (format nil "no variable named ~A" name)))
                 (t (let ((result (%call-in-stop
                                   (car entry)
                                   (lambda ()
                                     (%eval-in-frame expression (cdr entry)
                                                     (%frame-package (cdr entry) (session-package session)))))))
                      (if (eq (car result) :ok)
                          (let ((value (cadr result)))
                            (dotcl-thread:with-lock-held (*state-lock*)
                              (setf (cdr binding) value))
                            (ok "value" (%print value)
                                "type" (%print (type-of value))
                                "variablesReference" (%var-ref (%children value))))
                          (fail (cadr result))))))))
        ((string= command "variables")
         (let ((bindings (dotcl-thread:with-lock-held (*state-lock*)
                           (gethash (jget args "variablesReference") *var-refs*))))
           (ok "variables"
               (map 'vector (lambda (b)
                              (list :obj "name" (%binding-name b)
                                    "value" (%print (cdr b))
                                    "type" (%print (type-of (cdr b)))
                                    "variablesReference" (%var-ref (%children (cdr b)))))
                    bindings))))
        ((and (string= command "evaluate")
              (jget args "frameId")
              (not (%frame (jget args "frameId"))))
         (fail "the frame is no longer valid (its thread has resumed)"))
        ((and (string= command "evaluate")
              (%restart-command (jget args "expression" "")))
         (let ((cmd (%restart-command (jget args "expression")))
               (stop (%stop-for-evaluate args)))
           (cond ((null stop) (fail "no thread stopped on a condition"))
                 ((eq (first cmd) :restarts)
                  (ok "result" (format nil "~{~A~^~%~}"
                                       (loop for r in (stop-restarts stop)
                                             for i from 0
                                             collect (format nil "~D: [~S] ~A" i (restart-name r)
                                                             (or (ignore-errors (princ-to-string r))
                                                                 ""))))
                      "variablesReference" 0))
                 (t (let ((why (%invoke-restart session stop (second cmd) (cddr cmd))))
                      (if why
                          (fail why)
                          (ok "result" (format nil "invoked restart ~A" (second cmd))
                              "variablesReference" 0)))))))
        ((string= command "evaluate")
         (let* ((expression (jget args "expression"))
                (entry (and (jget args "frameId") (%frame (jget args "frameId"))))
                (package (%frame-package (and entry (cdr entry)) (session-package session)))
                (result (if entry
                            (%call-in-stop (car entry)
                                           (lambda ()
                                             (%eval-in-frame expression (cdr entry) package)))
                            (handler-case
                                (cons :ok (multiple-value-list
                                           (%eval-in-frame expression nil package)))
                              (error (e) (list :error (princ-to-string e)))))))
           (if (eq (car result) :ok)
               (let ((value (cadr result)))
                 (ok "result" (format nil "~{~A~^, ~}" (mapcar #'%print (cdr result)))
                     "variablesReference" (%var-ref (%children value))))
               (fail (cadr result)))))
        ((string= command "continue")
         (let ((stop (%find-stop (jget args "threadId"))))
           (when stop
             (%set-step (stop-thread stop) nil)
             (%resume stop :continue))
           (ok "allThreadsContinued" :false)))
        ((member command '("next" "stepIn" "stepOut") :test #'string=)
         (let ((stop (%find-stop (jget args "threadId"))))
           (if stop
               (progn
                 (%set-step (stop-thread stop)
                            (cons (cond ((string= command "next") :next)
                                        ((string= command "stepIn") :in)
                                        (t :out))
                                  (length (stop-frames stop))))
                 (%resume stop :continue)
                 (ok))
               (fail "the thread is not stopped"))))
        ((string= command "disconnect")
         (%clear-breakpoints)
         (dotcl-thread:with-lock-held (*state-lock*)
           (clrhash *steps*)
           (setf *stepping* nil))
         (ok)
         (dolist (stop (dotcl-thread:with-lock-held (*state-lock*) (copy-list *stops*)))
           (%post stop :continue))
         (setf (session-open session) nil))
        (t (fail (format nil "unsupported request ~A" command)))))))

(defparameter *max-message-length* (* 16 1024 1024)
  "The largest Content-Length a client may announce. The body is allocated before it is read,
and a client that has not authenticated yet can announce anything.")

(defun %json-object-p (message)
  "Whether MESSAGE, a decoded JSON value, is a JSON object (the only shape a DAP message has)."
  (and (consp message) (eq (car message) :obj)))

(defun %next-message (session)
  "The next message of SESSION: one a gate already read from this connection, else one read
now. NIL at the end of the input or when the input is not a message."
  (let ((replay (dotcl-thread:with-lock-held (*state-lock*) (pop (session-backlog session)))))
    (or replay
        (handler-case (read-message (session-stream session) :max-length *max-message-length*)
          (error () nil)))))

(defun %serve (session)
  (unwind-protect
       (loop while (session-open session)
             do (let ((message (%next-message session)))
                  (unless message (return))
                  ;; Anything but a JSON object (an array, a number, null, a string) is not a
                  ;; DAP message: the connection is closed, and the server goes on.
                  (unless (%json-object-p message)
                    (%log "closing a connection that sent something that is not a JSON object")
                    (return))
                  (when (equal (jget message "type") "request")
                    (handler-case (handle-request session message)
                      (error (e)
                        (ignore-errors
                         (%respond session message :success nil
                                                   :message (princ-to-string e))))))))
    (setf (session-open session) nil)
    (%clear-breakpoints)
    (ignore-errors (close (session-stream session)))
    (let ((watcher (session-watcher session)))
      (when watcher
        (ignore-errors (dotcl-thread:thread-join watcher))
        (dotcl-thread:with-lock-held (*state-lock*)
          (setf *internal-threads* (remove watcher *internal-threads*)))))
    (%log "client disconnected")))

(defun %close-session (session)
  "Make SESSION's serving loop end: a read on a closed stream fails."
  (when session
    (setf (session-open session) nil)
    (ignore-errors (close (session-stream session)))))

(defparameter *gate-timeout* 10
  "Seconds a connection may stay silent in the gate before it is closed.")

(defun %gate (server socket stream address port)
  "Serve a connection that arrived while a session is attached and a token is required, as a
session that can do nothing: it answers INITIALIZE (so a client that waits for the answer before
it attaches works as it does on a server without a session), and an attach or launch. With the
right token the attached session is closed and the connection is queued to take its place (the
attach request is replayed into the new session); with a wrong one, or when anything else goes
wrong or the connection stays silent for *GATE-TIMEOUT* seconds, the connection is closed and
the attached session is left alone. Nothing but initialize is ever handled here."
  (let ((tmp (make-session :stream stream :token (server-token server) :authenticated nil))
        (backlog '()) (ok nil))
    (unwind-protect
         (handler-case
             (loop repeat 8
                   do (let ((message (read-message stream :max-length *max-message-length*)))
                        (unless (and message (%json-object-p message)) (return))
                        (let ((command (jget message "command")))
                          (cond ((not (stringp command)) (return))
                                ((string= command "initialize")
                                 (handle-request tmp message))
                                ((member command '("attach" "launch") :test #'string=)
                                 (if (%token-equal (jget (jget message "arguments" '(:obj)) "token")
                                                   (server-token server))
                                     (setf ok t backlog (list message))
                                     (%respond tmp message :success nil :message "authentication failed"))
                                 (return))
                                (t (%respond tmp message :success nil
                                                         :message "not authenticated: attach or launch with the token first"))))))
           (error () nil))
      (cond ((and ok (not (server-closed server)))
             (ignore-errors (setf (dotcl-bsd-sockets:sockopt-receive-timeout socket) nil))
             (let ((session (server-session server)))
               (when (and session (session-open session))
                 (%log "client replaced by a new connection")
                 (%close-session session)))
             (let ((old (dotcl-thread:with-lock-held (*state-lock*)
                          (prog1 (server-pending server)
                            (setf (server-pending server)
                                  (list (list stream address port backlog tmp)))))))
               (dolist (entry old) (ignore-errors (close (first entry))))))
            (t (%log "a connection that did not authenticate was closed")
               (ignore-errors (close stream)))))))

(defun %accept-loop (server)
  "Accept connections for as long as the socket is open. A new client replaces the one being
served: that session is closed here, and the serving thread takes the newest connection when the
old session has finished. When the server has a token, a new connection replaces an attached
session only after it has authenticated (see %GATE): a connection that has not proven anything
cannot cut an editor off."
  (loop
    (multiple-value-bind (stream address port sock)
        (handler-case
            (multiple-value-bind (s address port)
                (dotcl-bsd-sockets:socket-accept (server-socket server))
              (values (dotcl-bsd-sockets:socket-make-stream
                       s :element-type '(unsigned-byte 8))
                      address port s))
          (error () (setf (server-closed server) t) (return)))
      (let ((session (server-session server)))
        (if (and (server-token server) session (session-open session))
            (progn
              ;; One gate at a time: the newest unauthenticated connection ends the older one.
              (let ((previous (dotcl-thread:with-lock-held (*state-lock*)
                                (prog1 (server-gate-stream server)
                                  (setf (server-gate-stream server) stream)))))
                (when previous (ignore-errors (close previous))))
              (ignore-errors (setf (dotcl-bsd-sockets:sockopt-receive-timeout sock) *gate-timeout*))
              (dotcl-thread:make-thread (lambda () (%gate server sock stream address port))
                                        :name "dap-gate"))
            (let ((old (dotcl-thread:with-lock-held (*state-lock*)
                         (prog1 (server-pending server)
                           (setf (server-pending server) (list (list stream address port nil nil)))))))
              (dolist (entry old) (ignore-errors (close (first entry))))
              (when (and session (session-open session))
                (%log "client replaced by a new connection")
                (%close-session session))))))))

(defun %next-connection (server)
  "The newest accepted connection as (stream address port backlog), waiting for one;
NIL once the server is closed."
  (loop
    (let ((entry (dotcl-thread:with-lock-held (*state-lock*)
                   (pop (server-pending server)))))
      (when entry (return entry))
      (when (server-closed server) (return nil))
      (sleep 0.02))))

(defun start-server (&key (host "127.0.0.1") (port 0) token)
  "Listen for a DAP client on HOST:PORT (0 picks a free port) and serve one
session at a time in a background thread. A client that connects while another
is attached replaces it. With TOKEN (a string), a client must send it as
arguments.token of its attach or launch request. Returns the server; SERVER-PORT
tells the port."
  (when *server* (stop-server))
  (let* ((socket (dotcl-socket:make-server-socket host port))
         (server (make-server :socket socket :port (dotcl-socket:local-port socket) :token token)))
    (setf *start-output* *standard-output*)
    (setf (server-owner server) (dotcl:current-thread))
    (let ((acceptor (dotcl-thread:make-thread (lambda () (%accept-loop server))
                                              :name "dap-accept")))
      (setf (server-acceptor server) acceptor)
      (dotcl-thread:with-lock-held (*state-lock*) (push acceptor *internal-threads*)))
    (setf (server-thread server)
          (dotcl-thread:make-thread
           (lambda ()
             (loop
               (let ((entry (%next-connection server)))
                 (unless entry (return))
                 (destructuring-bind (stream address port backlog tmp) entry
                   (let ((session (make-session :stream stream :backlog backlog
                                                :seq (if tmp (session-seq tmp) 0)
                                                :client (and tmp (session-client tmp))
                                                :token (server-token server)
                                                :authenticated (null (server-token server)))))
                     (setf (server-session server) session)
                     (%log "client connected from ~A:~D" (%address-text address) port)
                     (%serve session))))))
           :name "dap-server"))
    (setf *server* server)))

(defun stop-server (&optional (server *server*))
  (when server
    (let ((session (server-session server)))
      (when session
        (setf (session-open session) nil)
        (ignore-errors (close (session-stream session)))))
    (%clear-breakpoints)
    (setf (server-closed server) t)
    (dotcl-socket:socket-close (server-socket server))
    (dolist (entry (dotcl-thread:with-lock-held (*state-lock*)
                     (prog1 (server-pending server) (setf (server-pending server) '()))))
      (ignore-errors (close (first entry))))
    (when (eq server *server*) (setf *server* nil))
    t))

;;; Jack-in: start a server for an editor that has started this Lisp in a
;;; terminal. The editor passes everything in environment variables (a token
;;; must not be on a command line):
;;;   DOTCL_DAP_TOKEN      the token a client must send (required, 16 characters or more; JACK-IN
;;;                        removes it from the environment as soon as it has read it)
;;;   DOTCL_DAP_PORT_FILE  a file the editor made (mode 0600, in a private
;;;                        directory); the port is written to it
;;;   DOTCL_DAP_PROJECT    a directory ASDF searches for systems
;;;   DOTCL_DAP_REGISTRY   directories (one per line) ASDF searches, with subdirectories
;;;   DOTCL_DAP_SYSTEMS    systems to load (one per line)
;;;   DOTCL_DAP_WAIT       when set, load the systems after a client attached

(defun attached-p ()
  "True when a client has attached to the current server."
  (let ((s (and *server* (server-session *server*))))
    (and s (session-open s) (session-attached s) t)))

(defun %env-lines (name)
  (let ((text (dotcl:getenv name)))
    (when (and text (plusp (length text)))
      (loop with start = 0
            for nl = (position #\Newline text :start start)
            for line = (string-trim '(#\Return #\Space) (subseq text start nl))
            when (plusp (length line)) collect line
            while nl do (setf start (1+ nl))))))

(defun %write-port-file (path port)
  "Write PORT into the file PATH, which must exist and not be a symbolic link."
  (when (dotnet:invoke (dotnet:new "System.IO.FileInfo" path) "LinkTarget")
    (error "the port file is a symbolic link: ~A" path))
  (unless (probe-file path)
    (error "the port file does not exist: ~A" path))
  ;; :OVERWRITE does not truncate, so a longer old content would stay after the port.
  (dotnet:static "System.IO.File" "WriteAllText" path "")
  (with-open-file (out path :direction :output :if-exists :overwrite)
    (format out "~D~%" port)))

(defvar *jack-in-finished* '()
  "The names of the systems JACK-IN has finished with, loaded or failed (newest first).")

(defun %load-jack-in-systems (names project registry wait timeout)
  (when names
    (when wait
      (loop repeat (* 20 timeout) until (attached-p) do (sleep 0.05)))
    (let ((out (%console)))
      (let ((*standard-output* (make-broadcast-stream)) (*error-output* (make-broadcast-stream)))
        (require "asdf"))
      (let ((asdf-initialize (find-symbol "INITIALIZE-SOURCE-REGISTRY" "ASDF"))
            (load-system (find-symbol "LOAD-SYSTEM" "ASDF")))
        (funcall asdf-initialize
                 `(:source-registry
                   ,@(mapcar (lambda (d) `(:tree ,d)) registry)
                   ,@(when project `((:directory ,project)))
                   :inherit-configuration))
        (dolist (name names)
          (format out "~&; loading system ~A~%" name)
          (finish-output out)
          (unwind-protect
               (handler-case
                   (let ((*standard-output* out) (*error-output* out))
                     (handler-bind ((warning #'muffle-warning))
                       (funcall load-system name)))
                 (error (e)
                   (format out "~&; Error loading ~A: ~A~%" name (%condition-text e))
                   (finish-output out)))
            (dotcl-thread:with-lock-held (*state-lock*)
              (push name *jack-in-finished*))))))))

(defparameter *jack-in-min-token-length* 16
  "The shortest token JACK-IN accepts.")

(defun jack-in (&key (timeout 300))
  "Start the server for an editor from the environment (see above): a free
port, the token, the port written to the port file; then load the systems named
in the environment. Returns the server; the REPL keeps its prompt."
  (let* ((token (prog1 (dotcl:getenv "DOTCL_DAP_TOKEN")
                  ;; The token must not stay in the environment: a system that is loaded
                  ;; starts child processes that would inherit it.
                  (dotcl:unsetenv "DOTCL_DAP_TOKEN")))
         (port-file (dotcl:getenv "DOTCL_DAP_PORT_FILE"))
         (project (let ((p (dotcl:getenv "DOTCL_DAP_PROJECT")))
                    (and p (plusp (length p)) (namestring (uiop-dir p)))))
         (registry (mapcar #'uiop-dir (%env-lines "DOTCL_DAP_REGISTRY")))
         (names (%env-lines "DOTCL_DAP_SYSTEMS"))
         (wait (let ((w (dotcl:getenv "DOTCL_DAP_WAIT"))) (and w (plusp (length w)))))
         (server (progn
                   ;; With no token every local process could run code through dotcl/eval.
                   (unless (and token (>= (length token) *jack-in-min-token-length*))
                     (error "jack-in needs DOTCL_DAP_TOKEN with at least ~D characters; not starting a server"
                            *jack-in-min-token-length*))
                   (start-server :port 0 :token token))))
    (when port-file
      (handler-case (%write-port-file port-file (server-port server))
        (error (e)
          (stop-server server)
          (error e))))
    (format (%console) "~&; dotcl-dap: listening on port ~D~%" (server-port server))
    (finish-output (%console))
    (when names
      (dotcl-thread:make-thread
       (lambda () (%load-jack-in-systems names project registry wait timeout))
       :name "dap-jack-in-load"))
    server))

(defun uiop-dir (path)
  "PATH as a directory name ending in a slash."
  (if (and (plusp (length path)) (char= (char path (1- (length path))) #\/))
      path
      (concatenate 'string path "/")))

(provide "dotcl-dap")
