;;; dotcl-async.lisp: promises and computations that can wait for them.
;;;
;;; Usage: (require "dotcl-async")
;;;
;;; The names ASYNC-FUNCTION, ASYNC, AWAIT, AWAIT-ALL and CAN-AWAIT-P mean what the
;;; clysm JS package's names of the same spelling mean. This file is host
;;; independent: it knows nothing about JavaScript. A host layer (the browser
;;; bridge, a Node connection) specialises THEN for its own promise objects and
;;; re-exports these symbols from its JS package.
;;;
;;; A COMPUTATION is a function started by ASYNC-FUNCTION / ASYNC. It may wait for a
;;; promise with AWAIT; waiting anywhere else is an error. Three backends. :AUTO takes
;;; :os-thread where the :THREAD-SUPPORT feature exists, else :green when the function
;;; started is an interpreted closure, else :run-to-completion:
;;;
;;;   :os-thread           each computation runs on a thread of its own and AWAIT
;;;                        parks that thread until the promise is settled.
;;;   :green               the computation is an interpreted closure (what EVAL makes
;;;                        where there is no Reflection.Emit, or under :interpret)
;;;                        run by a resumable evaluator on the host thread: AWAIT of a
;;;                        pending promise captures the continuation and returns to
;;;                        the scheduler; the promise callback resumes it. Compiled
;;;                        code cannot be suspended: a wait inside a compiled or .NET
;;;                        frame (mapcar's function, a callback) signals CANNOT-AWAIT.
;;;   :run-to-completion   the body runs at once, to the end, in the calling thread.
;;;                        AWAIT of a settled promise works; AWAIT of a pending one
;;;                        signals CANNOT-AWAIT. Also what :green does with a function
;;;                        that is not an interpreted closure.
;;;
;;; The evaluator of :green is the last section of this file. This stage runs the forms
;;; quote function if progn let let* setq block return-from tagbody go catch throw
;;; unwind-protect flet labels lambda and or when unless cond handler-bind handler-case
;;; the locally, one value per form, no macros but the global ones, no lambda-list
;;; defaults that wait.

(defpackage :dotcl-async
  (:use :cl)
  (:export #:async-function #:async #:await #:await-all #:can-await-p
           #:promise #:make-promise #:resolve #:reject #:promise-state #:promise-value
           #:then
           #:async-rejected #:async-rejected-reason
           #:cannot-await))

(in-package :dotcl-async)

;;; ------------------------------------------------------------------
;;; Conditions

(define-condition async-rejected (error)
  ((reason :initarg :reason :reader async-rejected-reason))
  (:report (lambda (c stream)
             (format stream "The awaited promise was rejected: ~A"
                     (let ((r (async-rejected-reason c)))
                       (if (typep r 'condition) (princ-to-string r) r))))))

(define-condition computation-killed (error) ()
  (:report (lambda (c s) (declare (ignore c)) (write-string "The computation was killed." s))))

(define-condition cannot-await (error)
  ((why :initarg :why :reader cannot-await-why))
  (:report (lambda (c stream) (write-string (cannot-await-why c) stream))))

;;; ------------------------------------------------------------------
;;; Promises

(defvar *backend* :auto
  "Internal. :AUTO picks :OS-THREAD where threads exist, else :GREEN for an interpreted closure,
   else :RUN-TO-COMPLETION. Bind to :OS-THREAD, :GREEN or :RUN-TO-COMPLETION to force a backend
   (:GREEN on a function that is not an interpreted closure runs to completion).")

(defun choose-backend (function &optional (threads-p (and (member :thread-support *features*) t)))
  "The backend a computation of FUNCTION runs on, under *BACKEND*."
  (case *backend*
    (:auto (cond (threads-p :os-thread)
                 ((green-closure-info function) :green)
                 (t :run-to-completion)))
    (:green (if (green-closure-info function) :green :run-to-completion))
    (t *backend*)))

(defclass promise ()
  ((state :initform :pending :accessor promise-state)
   (value :initform nil :accessor promise-value)
   (callbacks :initform nil :accessor %promise-callbacks)
   (lock :initform (dotcl:make-lock "promise") :reader %promise-lock)
   (computation :initform nil :accessor %promise-computation))
  (:documentation "A value that is not known yet. STATE is :PENDING, :FULFILLED or :REJECTED."))

(defun make-promise () (make-instance 'promise))

(defgeneric then (thenable on-fulfilled on-rejected)
  (:documentation "Call ON-FULFILLED with the value, or ON-REJECTED with the reason, once THENABLE
   is settled (at once, in the calling thread, when it already is; else in the thread that
   settles it). A host layer adds methods for its own promise objects."))

(defun %settle (promise state value)
  (let ((callbacks nil))
    (dotcl:acquire-lock (%promise-lock promise))
    (unwind-protect
         (when (eq (promise-state promise) :pending)
           (setf (promise-state promise) state
                 (promise-value promise) value
                 callbacks (reverse (%promise-callbacks promise))
                 (%promise-callbacks promise) nil))
      (dotcl:release-lock (%promise-lock promise)))
    (dolist (cb callbacks) (funcall cb state value))
    (and callbacks t)))

(defun resolve (promise value)
  "Fulfil PROMISE with VALUE. A promise that is already settled is left as it is."
  (%settle promise :fulfilled value)
  promise)

(defun reject (promise reason)
  "Reject PROMISE with REASON. A promise that is already settled is left as it is."
  (%settle promise :rejected reason)
  promise)

(defmethod then ((p promise) on-fulfilled on-rejected)
  (let ((now nil))
    (dotcl:acquire-lock (%promise-lock p))
    (unwind-protect
         (if (eq (promise-state p) :pending)
             (push (lambda (state value)
                     (if (eq state :fulfilled) (funcall on-fulfilled value) (funcall on-rejected value)))
                   (%promise-callbacks p))
             (setq now (cons (promise-state p) (promise-value p))))
      (dotcl:release-lock (%promise-lock p)))
    (when now
      (if (eq (car now) :fulfilled) (funcall on-fulfilled (cdr now)) (funcall on-rejected (cdr now))))
    p))

(defun thenable-p (x)
  (and (not (null x)) (not (symbolp x)) (not (numberp x)) (not (stringp x))
       (compute-applicable-methods #'then (list x #'identity #'identity))
       t))

;;; ------------------------------------------------------------------
;;; Computations

(defvar *computation* nil "The computation the current code runs in, or NIL.")

(defstruct computation (backend :os-thread) (promise nil) (thread nil))

(defun can-await-p ()
  "True if AWAIT can wait for a promise that is not settled yet here. In a :green
   computation it is true only for the evaluator's own code, never in a compiled or .NET frame."
  (and *computation* (eq (computation-backend *computation*) :os-thread) t))

(defun %run-body (function args promise)
  "Run FUNCTION on ARGS and settle PROMISE with what comes of it."
  (let ((done nil))
    (unwind-protect
         (handler-case (let ((value (apply function args)))
                         (setq done t)
                         (resolve promise value))
           (error (e) (setq done t) (reject promise e)))
      (unless done
        (reject promise (make-condition 'simple-error
                                        :format-control "The computation was left by a non-local exit."
                                        :format-arguments nil))))))

(defun async-function (function)
  "A function that calls FUNCTION as a computation of its own, which may wait with AWAIT,
   and returns a promise of its value (rejected with the condition if FUNCTION signals an
   error it does not handle)."
  (lambda (&rest args)
    (let ((promise (make-promise)))
      (ecase (choose-backend function)
        (:green
         (%green-start function args promise))
        (:os-thread
         (let ((c (make-computation :backend :os-thread :promise promise)))
           (dotcl:make-thread (lambda () (let ((*computation* c)) (%run-body function args promise)))
                              :name "dotcl-async computation")))
        (:run-to-completion
         (let ((*computation* (make-computation :backend :run-to-completion :promise promise)))
           (%run-body function args promise))))
      promise)))

(defun async (function &rest args)
  "Start FUNCTION (applied to ARGS) as a computation of its own and return its promise at once."
  (apply (async-function function) args))

(defun await (promise)
  "Wait until PROMISE is settled; return its value, or signal ASYNC-REJECTED if it is rejected.
   A value that is not a promise is returned as it is. Only a computation can wait."
  (unless *computation*
    (error 'cannot-await :why "AWAIT cannot wait here: not in a computation of ASYNC-FUNCTION."))
  (if (not (thenable-p promise))
      promise
      (let ((state nil) (value nil)
            (lock (dotcl:make-lock "await"))
            (cv (dotcl:make-condition-variable)))
        (then promise
              (lambda (v) (dotcl:acquire-lock lock) (setq state :fulfilled value v)
                (dotcl:condition-broadcast cv) (dotcl:release-lock lock))
              (lambda (r) (dotcl:acquire-lock lock) (setq state :rejected value r)
                (dotcl:condition-broadcast cv) (dotcl:release-lock lock)))
        (dotcl:acquire-lock lock)
        (unwind-protect
             (loop while (null state)
                   do (unless (can-await-p)
                        (error 'cannot-await
                               :why "AWAIT cannot wait here: the promise is pending and this build has no way to suspend the computation."))
                      (dotcl:condition-wait cv lock))
          (dotcl:release-lock lock))
        (if (eq state :fulfilled)
            value
            (error 'async-rejected :reason value)))))

(defun await-all (promises)
  "Wait for every promise of the list PROMISES; return the list of their values, in order.
   Signals ASYNC-REJECTED as soon as one is rejected."
  (await (%all-promise promises)))

(defun %all-promise (promises)
  (let* ((n (length promises)) (results (make-array n)) (remaining n)
         (all (make-promise)) (lock (dotcl:make-lock "await-all")))
    (if (zerop n)
        (resolve all nil)
        (loop for p in promises for i from 0
              do (let ((i i))
                   (if (thenable-p p)
                       (then p
                             (lambda (v)
                               (dotcl:acquire-lock lock)
                               (setf (aref results i) v)
                               (let ((last (zerop (decf remaining))))
                                 (dotcl:release-lock lock)
                                 (when last (resolve all (coerce results 'list)))))
                             (lambda (r) (reject all r)))
                       (progn (dotcl:acquire-lock lock)
                              (setf (aref results i) p)
                              (let ((last (zerop (decf remaining))))
                                (dotcl:release-lock lock)
                                (when last (resolve all (coerce results 'list)))))))))
    all))

;;; ------------------------------------------------------------------
;;; The :green backend: a resumable evaluator (continuation passing, trampolined)
;;;
;;; It runs the body of an interpreted closure (the interpreter keeps it as the
;;; eighth element of the closure's info list) in the interpreter's own lexical
;;; environment, so variables are shared with interpreted callers. Every step returns
;;; a thunk or one of the markers *GDONE* / *GYIELD*; AWAIT of a pending promise
;;; stores the continuation in a promise callback and returns *GYIELD*.
;;;
;;; Per green thread (a GTH) the CLEANUPS list holds, innermost first, everything that
;;; has to be undone when control leaves a form: (:uwp env . forms) cleanup forms,
;;; (:bind sym old saved) a dynamic binding, (:catch tag k), (:handlers . records) a
;;; handler cluster, (:mask . cell) the cluster cell whose handlers are running.
;;; A non-local exit runs the entries down to the target tail, in order.

(defstruct (gth (:constructor %make-gth)) comp (cleanups nil) (killed nil) (kill-fn nil) (done nil))

(defun %cc (name)
  "The interpreter's own symbol NAME (the env keys and specials live in DOTCL-INTERNAL)."
  ;; INTERN, not FIND-SYMBOL: a key such as %MINI-MACROS is made lazily, so it may not exist yet when
  ;; this file loads, and a NIL key would silently not be the interpreter's.
  (values (intern (string-upcase name) "DOTCL-INTERNAL")))
(defvar *k-macros* (%cc "%mini-macros"))
(defvar *k-sm* (%cc "*symbol-macros*"))
(defvar *k-gsm* (%cc "*global-symbol-macros*"))
(defvar *k-sm-env* (%cc "*sm-interp-env*"))
(defvar *k-exp-macros* (%cc "*interp-expansion-macros*"))
(defvar *k-exp-env* (%cc "*interp-expansion-env*"))
(defvar *k-sm-marker* (symbol-value (%cc "*%mini-symbol-macro-marker*")))

(defvar *th* nil "The green thread being run.")
(defvar *gdone* (make-symbol "DONE"))
(defvar *gyield* (make-symbol "YIELD"))
(defvar *gunbound* (make-symbol "UNBOUND"))

(define-condition green-unsupported (error)
  ((what :initarg :what :reader green-unsupported-what))
  (:report (lambda (c s)
             (format s "The :green backend of DOTCL-ASYNC does not run ~S yet." (green-unsupported-what c)))))

(defmacro step* (&body body) `(lambda () ,@body))

(defun green-closure-info (f)
  "The info list of F when F is an interpreted closure the evaluator can run, else NIL."
  (and (functionp f)
       (let ((info (dotcl-internal::%fn-interp-info f)))
         (and (consp info) (nthcdr 7 info) info))))

;;; Values. A form's continuation gets its primary value, or a GMV holding the list of
;;; values when there are not exactly one. Whoever needs one value takes (%G-1 v).
(defstruct (gmv (:constructor %gmv (list))) list)
(declaim (inline %g-1 %g-pack %g-list))
(defun %g-1 (v) (if (gmv-p v) (car (gmv-list v)) v))
(defun %g-pack (list) (if (and list (null (cdr list))) (car list) (%gmv list)))
(defun %g-list (v) (if (gmv-p v) (gmv-list v) (list v)))
(defmacro %g1k ((var) &body body)
  "A continuation that takes the primary value only."
  (let ((raw (gensym "RAW")))
    `(lambda (,raw) (let ((,var (%g-1 ,raw))) ,@body))))

(defun %g-strip (body)
  "BODY without leading declarations and, when more follows it, a docstring."
  (when (and (stringp (car body)) (cdr body)) (setq body (cdr body)))
  (loop while (and (consp (car body)) (eq (caar body) 'declare)) do (setq body (cdr body)))
  body)

;;; --- dynamic bindings of a thread ----------------------------------

(defun %g-cur (sym) (if (boundp sym) (symbol-value sym) *gunbound*))
(defun %g-set (sym v) (if (eq v *gunbound*) (makunbound sym) (setf (symbol-value sym) v)))

(defun %g-switch-out (th)
  (dolist (e (gth-cleanups th))
    (when (eq (car e) :bind)
      (setf (fourth e) (%g-cur (second e)))
      (%g-set (second e) (third e)))))

(defun %g-switch-in (th)
  (dolist (e (reverse (gth-cleanups th)))
    (when (eq (car e) :bind)
      (setf (third e) (%g-cur (second e)))
      (%g-set (second e) (fourth e)))))

(defun %g-unwind-to (target thunk)
  "Leave the forms between the current cleanups and TARGET (a tail of them), then run THUNK."
  (let ((th *th*))
    (loop
      (let ((cl (gth-cleanups th)))
        (when (or (eq cl target) (null cl)) (return (step* (funcall thunk))))
        (setf (gth-cleanups th) (cdr cl))
        (let ((e (car cl)))
          (case (car e)
            (:bind (%g-set (second e) (third e)))
            (:uwp (return (%g-seq (cddr e) (cadr e)
                                  (lambda (v) (declare (ignore v)) (%g-unwind-to target thunk)))))))))))

;;; --- the evaluator --------------------------------------------------

(defun %g-seq (forms env k)
  (cond ((null forms) (step* (funcall k nil)))
        ((null (cdr forms)) (%g-ev (car forms) env k))
        (t (%g-ev (car forms) env (lambda (v) (declare (ignore v)) (%g-seq (cdr forms) env k))))))

(defun %g-args (forms env k)
  (if (null forms)
      (step* (funcall k nil))
      (%g-ev (car forms) env
             (%g1k (v) (%g-args (cdr forms) env (lambda (rest) (step* (funcall k (cons v rest)))))))))

(defun %g-env-entry (key env) (cdr (assoc key env)))

(defun %g-function (spec env)
  (cond ((and (consp spec) (eq (car spec) 'lambda))
         (dotcl.cil-compiler::%mini-make-closure spec env))
        ((and (symbolp spec) (dotcl.cil-compiler::%mini-fdefn spec env)))
        ((and (consp spec) (eq (car spec) 'setf)
              (dotcl.cil-compiler::%mini-fdefn spec env)))
        (t (fdefinition spec))))

(defun %g-ev (form env k)
  (cond
    ((symbolp form)
     (if (or (null form) (eq form t) (keywordp form))
         (step* (funcall k form))
         (let ((b (assoc form env)))
           (cond ((null b) (%g-free-var form env k))
                 ((and (consp (cdr b)) (eq (cadr b) *k-sm-marker*))
                  (%g-ev (caddr b) env k))
                 (t (step* (funcall k (cdr b))))))))
    ((atom form) (step* (funcall k form)))
    (t
     (let ((op (car form)))
       (case op
         (quote (step* (funcall k (cadr form))))
         (function (let ((f (%g-function (cadr form) env))) (step* (funcall k f))))
         (lambda (let ((f (%g-function form env))) (step* (funcall k f))))
         (if (%g-ev (cadr form) env
                    (%g1k (v) (cond (v (%g-ev (caddr form) env k))
                                      ((cdddr form) (%g-ev (cadddr form) env k))
                                      (t (step* (funcall k nil)))))))
         ((progn) (%g-seq (cdr form) env k))
         ((locally) (%g-seq (%g-strip (cdr form)) env k))
         (the (%g-ev (caddr form) env k))
         (when (%g-ev (cadr form) env (%g1k (v) (if v (%g-seq (cddr form) env k) (step* (funcall k nil))))))
         (unless (%g-ev (cadr form) env (%g1k (v) (if v (step* (funcall k nil)) (%g-seq (cddr form) env k)))))
         (and (cond ((null (cdr form)) (step* (funcall k t)))
                    ((null (cddr form)) (%g-ev (cadr form) env k))
                    (t (%g-ev (cadr form) env
                              (%g1k (v) (if v (%g-ev (cons 'and (cddr form)) env k) (step* (funcall k nil))))))))
         (or (cond ((null (cdr form)) (step* (funcall k nil)))
                   ((null (cddr form)) (%g-ev (cadr form) env k))
                   (t (%g-ev (cadr form) env
                             (%g1k (v) (if v (step* (funcall k v)) (%g-ev (cons 'or (cddr form)) env k)))))))
         (cond (%g-cond (cdr form) env k))
         (setq (%g-setq (cdr form) env k))
         (let (%g-let (cadr form) (cddr form) env k nil))
         (let* (%g-let (cadr form) (cddr form) env k t))
         (block (let ((entry (list* (cadr form) k (gth-cleanups *th*))))
                  (%g-seq (cddr form)
                          (acons '%green-blocks (acons (cadr form) (cdr entry) (%g-env-entry '%green-blocks env)) env)
                          k)))
         (return-from
          (let ((e (assoc (cadr form) (%g-env-entry '%green-blocks env))))
            (unless e (error 'program-error :format-control "return-from: no block named ~S" :format-arguments (list (cadr form))))
            (%g-ev (caddr form) env
                   (lambda (v) (%g-unwind-to (cddr e) (lambda () (funcall (cadr e) v)))))))
         (tagbody (%g-tagbody (cdr form) env k))
         (go (let ((e (assoc (cadr form) (%g-env-entry '%green-tags env))))
               (unless e (error 'program-error :format-control "go: no tag named ~S" :format-arguments (list (cadr form))))
               (%g-unwind-to (cddr e) (lambda () (funcall (cadr e))))))
         (catch (%g-ev (cadr form) env
                       (%g1k (tag)
                         (let* ((th *th*) (saved (gth-cleanups th)))
                           (push (list :catch tag k) (gth-cleanups th))
                           (%g-seq (cddr form) env
                                   (lambda (v) (setf (gth-cleanups th) saved) (step* (funcall k v))))))))
         (throw (%g-ev (cadr form) env
                       (%g1k (tag)
                         (%g-ev (caddr form) env
                                (lambda (v)
                                  (let ((cell (loop for c on (gth-cleanups *th*)
                                                    when (and (eq (caar c) :catch) (eq (cadar c) tag)) return c)))
                                    (unless cell (error 'control-error :format-control "throw: no catch tag ~S" :format-arguments (list tag)))
                                    (%g-unwind-to (cdr cell) (lambda () (funcall (caddr (car cell)) v)))))))))
         (unwind-protect
          (let* ((th *th*) (saved (gth-cleanups th)) (cleanup (cddr form)))
            (push (list* :uwp env cleanup) (gth-cleanups th))
            (%g-ev (cadr form) env
                   (lambda (v)
                     (setf (gth-cleanups th) saved)
                     (%g-seq cleanup env (lambda (ignore) (declare (ignore ignore)) (step* (funcall k v))))))))
         (flet (%g-flet form env k nil))
         (labels (%g-flet form env k t))
         (handler-case (%g-handler-case form env k))
         (handler-bind (%g-handler-bind form env k))
         (values (%g-args (cdr form) env (lambda (args) (step* (funcall k (%g-pack args))))))
         (multiple-value-list (%g-ev (cadr form) env (lambda (v) (step* (funcall k (%g-list v))))))
         (multiple-value-bind (%g-mvb form env k))
         (multiple-value-call (%g-ev (cadr form) env
                                     (%g1k (f) (%g-mv-args (cddr form) env
                                                           (lambda (args) (%g-call f args k))))))
         (multiple-value-prog1 (%g-ev (cadr form) env
                                      (lambda (v) (%g-seq (cddr form) env
                                                          (lambda (ignore) (declare (ignore ignore)) (step* (funcall k v)))))))
         (restart-bind (%g-restart-bind form env k))
         (macrolet (%g-macrolet form env k))
         (symbol-macrolet (%g-symbol-macrolet form env k))
         (progv (%g-progv form env k))
         (eval-when (if (or (member :execute (cadr form)) (member 'cl:eval (cadr form)))
                        (%g-seq (cddr form) env k)
                        (step* (funcall k nil))))
         (load-time-value (let ((kept (dotcl-internal::%mini-memo form)))
                            (step* (funcall k (if kept
                                                  (car kept)
                                                  (car (dotcl-internal::%set-mini-memo
                                                        form (list (dotcl.cil-compiler::%mini-eval (cadr form) nil)))))))))
         (await (%g-ev (cadr form) env (%g1k (p) (%g-await p k))))
         (await-all (%g-ev (cadr form) env (%g1k (ps) (%g-await (%all-promise ps) k))))
         (can-await-p (step* (funcall k t)))
         (t (%g-call-form form env k)))))))

(defun %g-free-var (form env k)
  "A variable with no lexical binding: a symbol macro, else its dynamic / global value."
  (if (or (symbol-value *k-sm*) (plusp (hash-table-count (symbol-value *k-gsm*))))
      (multiple-value-bind (sm found) (dotcl.cil-compiler::lookup-symbol-macro form)
        (if found
            (%g-ev sm env k)
            (let ((exp (dotcl-internal::%macroexpand-1-or-self form)))
              (if (eq exp form)
                  (step* (funcall k (symbol-value form)))
                  (%g-ev exp env k)))))
      (step* (funcall k (symbol-value form)))))

(defun %g-expand (form env lex-macros)
  "One macroexpansion of FORM in ENV, with the macrolet / symbol-macrolet bindings in scope."
  (if (or (symbol-value *k-sm*) lex-macros)
      (let ((menv (dotcl.cil-compiler::%mini-macroexpand-env lex-macros env)))
        (progv (list *k-sm-env* *k-exp-macros* *k-exp-env*) (list env lex-macros menv)
          (dotcl-internal::%macroexpand-1-or-self form menv)))
      (macroexpand-1 form)))

(defun %g-macrolet (form env k)
  (let ((lex-macros '()))
    (dolist (def (cadr form))
      (push (cons (car def)
                  (dotcl.cil-compiler::%mini-eval
                   (dotcl.cil-compiler::%macrolet-expander-form (cadr def) (cddr def) (car def)) env))
            lex-macros))
    (%g-seq (%g-strip (cddr form))
            (acons *k-macros* (append (nreverse lex-macros) (%g-env-entry *k-macros* env)) env)
            k)))

(defun %g-symbol-macrolet (form env k)
  (when (dotcl.cil-compiler::symbol-macrolet-violation-p (cadr form) (cddr form))
    (error 'program-error))
  (let* ((th *th*) (saved (gth-cleanups th)) (new-env env) (new-sm (symbol-value *k-sm*)))
    (dolist (b (cadr form))
      (push (cons (car b) (list *k-sm-marker* (cadr b))) new-env)
      (push (cons (car b) (cadr b)) new-sm))
    (push (list :bind *k-sm* (symbol-value *k-sm*) nil) (gth-cleanups th))
    (setf (symbol-value *k-sm*) new-sm)
    (%g-seq (%g-strip (cddr form)) new-env
            (lambda (v) (%g-unwind-to saved (lambda () (funcall k v)))))))

(defun %g-progv (form env k)
  (%g-ev (cadr form) env
         (%g1k (syms)
           (%g-ev (caddr form) env
                  (%g1k (vals)
                    (let* ((th *th*) (saved (gth-cleanups th)))
                      (dolist (sym syms)
                        (push (list :bind sym (%g-cur sym) nil) (gth-cleanups th))
                        (if vals (setf (symbol-value sym) (pop vals)) (makunbound sym)))
                      (%g-seq (%g-strip (cdddr form)) env
                              (lambda (v) (%g-unwind-to saved (lambda () (funcall k v)))))))))))

(defun %g-call-form (form env k)
  (let* ((op (car form))
         (lex (and (or (symbolp op) (and (consp op) (eq (car op) 'setf)))
                   (not (dotcl.cil-compiler::%mini-macro-fn op env))
                   (dotcl.cil-compiler::%mini-fdefn op env)))
         (lex-macros (%g-env-entry *k-macros* env))
         (lex-macro (and (null lex) (or (symbolp op) (null op)) lex-macros
                         (dotcl.cil-compiler::%mini-macro-fn-in op lex-macros))))
    (cond (lex (%g-args (cdr form) env (lambda (args) (%g-call lex args k))))
          (lex-macro
           (%g-ev (funcall lex-macro form (dotcl.cil-compiler::%mini-macroexpand-env lex-macros env)) env k))
          ((and (consp op) (eq (car op) 'lambda))
           (%g-args (cdr form) env (lambda (args) (%g-call (%g-function op env) args k))))
          ;; the increment DOTIMES expands to; the compiler inlines it, nothing defines it
          ((and (symbolp op) (string= (symbol-name op) "%DOTIMES-1+"))
           (%g-ev (cadr form) env (%g1k (v) (step* (funcall k (1+ v))))))
          ((not (symbolp op)) (error 'program-error :format-control "~S is not a function name" :format-arguments (list op)))
          ((special-operator-p op) (error 'green-unsupported :what op))
          ((macro-function op) (%g-ev (%g-expand form env lex-macros) env k))
          (t (%g-args (cdr form) env (lambda (args) (%g-call (fdefinition op) args k)))))))

(defun %g-mv-args (forms env k)
  "Evaluate FORMS and call K with the list of all their values."
  (if (null forms)
      (step* (funcall k nil))
      (%g-ev (car forms) env
             (lambda (v) (%g-mv-args (cdr forms) env
                                     (lambda (rest) (step* (funcall k (append (%g-list v) rest)))))))))

(defun %g-mvb (form env k)
  "(multiple-value-bind vars values-form . body): bound as a LET of the quoted values."
  (let ((vars (cadr form)))
    (%g-ev (caddr form) env
           (lambda (v)
             (let ((vals (%g-list v)))
               (%g-let (mapcar (lambda (var) (list var (list 'quote (pop vals)))) vars)
                       (cdddr form) env k nil))))))

(defun %g-cond (clauses env k)
  (if (null clauses)
      (step* (funcall k nil))
      (let ((cl (car clauses)))
        (%g-ev (car cl) env
               (lambda (raw) (let ((v (%g-1 raw))) (cond ((null v) (%g-cond (cdr clauses) env k))
                                 ((cdr cl) (%g-seq (cdr cl) env k))
                                 (t (step* (funcall k v))))))))))

(defun %g-setq (pairs env k)
  "SETQ. A name that is a symbol macro (symbol-macrolet, or define-symbol-macro when no lexical
   variable hides it) is a SETF of its expansion (CLHS 5.1.2.4)."
  (if (null pairs)
      (step* (funcall k nil))
      (%g-ev (cadr pairs) env
             (%g1k (v)
               (let* ((var (car pairs)) (b (assoc var env))
                      (exp (cond ((and b (consp (cdr b)) (eq (cadr b) *k-sm-marker*)) (list (caddr b)))
                                 (b nil)
                                 ((or (symbol-value *k-sm*) (plusp (hash-table-count (symbol-value *k-gsm*))))
                                  (multiple-value-bind (sm found) (dotcl.cil-compiler::lookup-symbol-macro var)
                                    (if found
                                        (list sm)
                                        (let ((e (dotcl-internal::%macroexpand-1-or-self var)))
                                          (unless (eq e var) (list e)))))))))
                 (flet ((next () (if (cddr pairs) (%g-setq (cddr pairs) env k) (step* (funcall k v)))))
                   (if exp
                       (%g-ev (list 'setf (car exp) (list 'quote v)) env (lambda (r) (declare (ignore r)) (next)))
                       (progn
                         (if b (setf (cdr b) v) (setf (symbol-value var) v))
                         (next)))))))))

(defun %g-let (bindings body env k seq)
  (let* ((names (mapcar (lambda (b) (if (consp b) (car b) b)) bindings))
         (specials (union (intersection (dotcl.cil-compiler::%mini-body-special-decls body) names)
                          (remove-if-not #'dotcl.cil-compiler::%runtime-special-p names)))
         (th *th*) (saved (gth-cleanups th)) (body (%g-strip body)))
    (labels ((bind-one (sym v benv)
               (if (member sym specials)
                   (progn (push (list :bind sym (%g-cur sym) nil) (gth-cleanups th))
                          (setf (symbol-value sym) v)
                          benv)
                   (acons sym v benv)))
             (finish (benv)
               (%g-seq body benv
                       (lambda (v)
                         (if (eq (gth-cleanups th) saved)
                             (step* (funcall k v))
                             (%g-unwind-to saved (lambda () (funcall k v)))))))
             (next (bs benv acc)
               (if (null bs)
                   (let ((e benv))
                     (unless seq (dolist (p (reverse acc)) (setq e (bind-one (car p) (cdr p) e))))
                     (finish e))
                   (let* ((b (car bs)) (sym (if (consp b) (car b) b)) (init (if (consp b) (cadr b) nil)))
                     (%g-ev init (if seq benv env)
                            (%g1k (v)
                              (if seq
                                  (next (cdr bs) (bind-one sym v benv) acc)
                                  (next (cdr bs) benv (acons sym v acc)))))))))
      (next bindings env nil))))

(defun %g-tagbody (items env k)
  (let ((segs '()) (cur '()) (cname nil) (th *th*))
    (dolist (it items)
      (if (or (symbolp it) (integerp it))
          (progn (push (cons cname (nreverse cur)) segs) (setq cname it cur nil))
          (push it cur)))
    (push (cons cname (nreverse cur)) segs)
    (setq segs (nreverse segs))
    (let* ((cl (gth-cleanups th)) (tags nil) (env2 nil))
      (labels ((run (tail)
                 (if (null tail)
                     (step* (funcall k nil))
                     (%g-seq (cdar tail) env2 (lambda (v) (declare (ignore v)) (run (cdr tail)))))))
        (dolist (s (cdr segs))
          (let ((tail (member s segs)))
            (push (list* (car s) (lambda () (run tail)) cl) tags)))
        (setq env2 (acons '%green-tags (append tags (%g-env-entry '%green-tags env)) env))
        (run segs)))))

(defun %g-flet (form env k recursive)
  (let* ((defs (cadr form))
         (outer (%g-env-entry 'dotcl-internal::%mini-functions env))
         (cells (mapcar (lambda (d) (cons (car d) nil)) defs))
         (new-env (dotcl.cil-compiler::%mini-flet-hide-macros
                   defs (acons 'dotcl-internal::%mini-functions (append cells outer) env) env)))
    (loop for d in defs for cell in cells
          do (setf (cdr cell)
                   (dotcl.cil-compiler::%mini-make-closure
                    (dotcl.cil-compiler::%mini-fn-lambda
                     (cadr d) (if (consp (car d)) (cadr (car d)) (car d)) (cddr d))
                    (if recursive new-env env))))
    ;; FLET: the names are not visible inside the definitions, so what the
    ;; closures captured has none of the new cells (ENV, not NEW-ENV).
    (%g-seq (%g-strip (cddr form)) new-env k)))

;;; --- calls ----------------------------------------------------------

(defun %g-call (f args k)
  "Call function designator F on ARGS. An interpreted closure runs in this evaluator, so
   it may wait; anything else is a host call, one value, and cannot."
  (when (symbolp f) (setq f (fdefinition f)))
  (cond ((eq f #'funcall)
         (%g-call (car args) (cdr args) k))
        ((eq f #'apply)
         (%g-call (car args) (apply #'list* (cdr args)) k))
        ((eq f #'await) (%g-await (car args) k))
        ((eq f #'can-await-p) (step* (funcall k t)))
        ((gethash f (%g-intercepts))
         (funcall (gethash f (%g-intercepts)) args k))
        (t (let ((info (green-closure-info f)))
             (if info
                 (%g-call-closure info args k)
                 (step* (funcall k (%g-pack (multiple-value-list (apply f args))))))))))

(defun %g-bind-var (var val env specials)
  (if (member var specials)
      (progn (push (list :bind var (%g-cur var) nil) (gth-cleanups *th*))
             (setf (symbol-value var) val)
             env)
      (acons var val env)))

(defun %g-bind-walk (ps state env rest-args specials k)
  "Bind the lambda list PS to REST-ARGS extending ENV, evaluating defaults in this evaluator
   (so a default may wait), then call K with the new environment. A parameter in SPECIALS is
   bound dynamically, as an entry of the thread's cleanups."
  (if (null ps)
      (funcall k env)
      (let ((p (car ps)) (more (cdr ps)))
        (cond
          ((eq p '&optional) (%g-bind-walk more :optional env rest-args specials k))
          ((or (eq p '&rest) (eq p '&body)) (%g-bind-walk more :rest env rest-args specials k))
          ((eq p '&key) (%g-bind-walk more :key env rest-args specials k))
          ((eq p '&aux) (%g-bind-walk more :aux env rest-args specials k))
          ((eq p '&allow-other-keys) (%g-bind-walk more state env rest-args specials k))
          (t
           (flet ((cont (var val supp supp-val next)
                    (let ((e (%g-bind-var var val env specials)))
                      (when supp (setq e (%g-bind-var supp supp-val e specials)))
                      (%g-bind-walk more state e next specials k)))
                  (with-default (default thunk)
                    (if default
                        (%g-ev default env (lambda (dv) (funcall thunk (%g-1 dv))))
                        (funcall thunk nil))))
             (ecase state
               (:required (cont p (car rest-args) nil nil (cdr rest-args)))
               (:rest (cont p rest-args nil nil rest-args))
               (:optional
                (let* ((v (if (consp p) (car p) p))
                       (default (when (consp p) (cadr p)))
                       (sp (when (and (consp p) (cddr p)) (caddr p))))
                  (if rest-args
                      (cont v (car rest-args) sp t (cdr rest-args))
                      (with-default default (lambda (dv) (cont v dv sp nil nil))))))
               (:key
                (let* ((head (if (consp p) (car p) p))
                       (v (if (consp head) (cadr head) head))
                       (kw (if (consp head) (car head) (intern (symbol-name v) :keyword)))
                       (default (when (consp p) (cadr p)))
                       (sp (when (and (consp p) (cddr p)) (caddr p)))
                       (cell (do ((a rest-args (cddr a))) ((null a) nil)
                               (when (eq (car a) kw) (return a)))))
                  (if cell
                      (cont v (cadr cell) sp t rest-args)
                      (with-default default (lambda (dv) (cont v dv sp nil rest-args))))))
               (:aux
                (let ((v (if (consp p) (car p) p)) (init (when (consp p) (cadr p))))
                  (with-default init (lambda (dv) (cont v dv nil nil rest-args))))))))))))

(defun %g-call-closure (info args k)
  "Call the interpreted closure whose info list is INFO on ARGS, in this evaluator."
  (let* ((params (first info)) (cenv (second info)) (specials (third info)) (body (nth 7 info))
         (th *th*) (saved (gth-cleanups th)))
    (dotcl.cil-compiler::%mini-check-args params args)
    ;; the symbol macros in scope where the closure was made, as the interpreter's own call does
    (unless (eq (symbol-value *k-sm*) (fifth info))
      (push (list :bind *k-sm* (symbol-value *k-sm*) nil) (gth-cleanups th))
      (setf (symbol-value *k-sm*) (fifth info)))
    (%g-bind-walk
     params :required cenv args specials
     (lambda (new-env)
       (let ((checks (dotcl.cil-compiler::%mini-arg-decl-checks params body)))
         (when (and checks (not (dotcl.cil-compiler::%mini-safety-0-p cenv)))
           (dotcl.cil-compiler::%mini-check-arg-decls checks new-env specials)))
       (%g-seq (%g-strip body) new-env
               (lambda (v)
                 (if (eq (gth-cleanups th) saved)
                     (step* (funcall k v))
                     (%g-unwind-to saved (lambda () (funcall k v))))))))))

;;; --- conditions ------------------------------------------------------

(defun %g-handler-case (form env k)
  (let* ((th *th*) (saved (gth-cleanups th))
         (recs (mapcar (lambda (c) (list :case (car c) c env k)) (cddr form))))
    (when (find :no-error (cddr form) :key #'car) (error 'green-unsupported :what :no-error))
    (push (list* :handlers recs) (gth-cleanups th))
    (%g-ev (cadr form) env (lambda (v) (setf (gth-cleanups th) saved) (step* (funcall k v))))))

(defun %g-handler-bind (form env k)
  (let* ((th *th*) (saved (gth-cleanups th)) (bindings (cadr form)) (recs '()))
    (labels ((next (bs)
               (if (null bs)
                   (progn (push (list* :handlers (nreverse recs)) (gth-cleanups th))
                          (%g-seq (cddr form) env
                                  (lambda (v) (setf (gth-cleanups th) saved) (step* (funcall k v)))))
                   (%g-ev (cadr (car bs)) env
                          (lambda (fn) (push (list :bind (car (car bs)) fn) recs) (next (cdr bs)))))))
      (next bindings))))

(defun %g-signal (c &optional on-unhandled)
  "Run the green handlers for condition C, innermost cluster first. A handler-case clause
   unwinds to its handler-case and runs the clause there; a handler-bind handler that
   returns declines. Nobody handling it rejects the computation."
  (let ((th *th*))
    (labels ((search-from (l)
               (cond ((null l) (unhandled))
                     ((eq (caar l) :mask) (search-from (cdr (cdar l))))
                     ((eq (caar l) :handlers) (try (cdar l) l))
                     (t (search-from (cdr l)))))
             (try (recs l)
               (cond ((null recs) (search-from (cdr l)))
                     ((not (typep c (second (car recs)))) (try (cdr recs) l))
                     ((eq (first (car recs)) :case)
                      (destructuring-bind (kind type clause henv hk) (car recs)
                        (declare (ignore kind type))
                        (%g-unwind-to (cdr l)
                                      (lambda ()
                                        (let ((var (car (cadr clause))))
                                          (%g-seq (cddr clause) (if var (acons var c henv) henv) hk))))))
                     (t (let ((saved (gth-cleanups th)))
                          (push (cons :mask l) (gth-cleanups th))
                          (%g-call (third (car recs)) (list c)
                                   (lambda (v) (declare (ignore v))
                                     (setf (gth-cleanups th) saved)
                                     (try (cdr recs) l)))))))
             (unhandled ()
               (if on-unhandled
                   (funcall on-unhandled)
                   (%g-unwind-to nil (lambda () (%g-finish th :rejected c))))))
      (search-from (gth-cleanups th)))))

;;; --- signal, warn, restarts -------------------------------------------
;;;
;;; The host's handler and restart stacks belong to the host thread, so they cannot hold what a
;;; green thread established across a wait. RESTART-BIND, SIGNAL, WARN, CERROR and the functions
;;; that look restarts up are run here, on the thread's own cleanups; anything the evaluator does
;;; not find there is left to the host function (restarts the host code established).

(defstruct (green-restart (:conc-name gr-)) name fn cl kont report test interactive)

(defun %g-host (f args k)
  (step* (funcall k (%g-pack (multiple-value-list (apply f args))))))

(defun %g-restart-bind (form env k)
  (let ((forms '()))
    (dolist (b (cadr form))
      (push (cadr b) forms)
      (loop for (nil f) on (cddr b) by #'cddr do (push f forms)))
    (%g-args (nreverse forms) env
             (lambda (vals)
               (let* ((th *th*) (saved (gth-cleanups th)) (recs '()))
                 (dolist (b (cadr form))
                   (let ((r (make-green-restart :name (car b) :fn (pop vals))))
                     (loop for (key nil) on (cddr b) by #'cddr
                           do (let ((v (pop vals)))
                                (case key
                                  (:report-function (setf (gr-report r) v))
                                  (:test-function (setf (gr-test r) v))
                                  (:interactive-function (setf (gr-interactive r) v)))))
                     (push r recs)))
                 (push (cons :restarts (nreverse recs)) (gth-cleanups th))
                 (%g-seq (%g-strip (cddr form)) env
                         (lambda (v) (setf (gth-cleanups th) saved) (step* (funcall k v)))))))))

(defun %g-green-restarts ()
  (let ((all '()))
    (dolist (e (gth-cleanups *th*))
      (when (eq (car e) :restarts) (dolist (r (cdr e)) (push r all))))
    (nreverse all)))

(defun %g-find-green-restart (designator condition)
  (if (green-restart-p designator)
      designator
      (find-if (lambda (r)
                 (and (eq (gr-name r) designator)
                      (or (null (gr-test r)) (null condition) (funcall (gr-test r) condition))))
               (%g-green-restarts))))

(defun %g-invoke-restart (r args k)
  (if (gr-kont r)
      (%g-unwind-to (gr-cl r) (lambda () (funcall (gr-kont r) args)))
      (%g-call (gr-fn r) args k)))

(defun %g-condition (datum args default-type)
  (cond ((typep datum 'condition) datum)
        ((stringp datum) (make-condition default-type :format-control datum :format-arguments args))
        (t (apply #'make-condition datum args))))

(defun %g-i-signal (args k)
  (%g-signal (%g-condition (car args) (cdr args) 'simple-condition)
             (lambda () (step* (funcall k nil)))))

(defun %g-i-warn (args k)
  (let* ((th *th*) (saved (gth-cleanups th))
         (c (%g-condition (car args) (cdr args) 'simple-warning)))
    (unless (typep c 'warning) (error 'type-error :datum c :expected-type 'warning))
    (push (list :restarts (make-green-restart :name 'muffle-warning :cl saved
                                              :kont (lambda (args) (declare (ignore args)) (step* (funcall k nil)))))
          (gth-cleanups th))
    (%g-signal c (lambda ()
                   (setf (gth-cleanups th) saved)
                   (format *error-output* "~&WARNING: ~A~%" c)
                   (step* (funcall k nil))))))

(defun %g-i-cerror (args k)
  (let* ((th *th*) (saved (gth-cleanups th))
         (c (%g-condition (cadr args) (cddr args) 'simple-error)))
    (push (list :restarts (make-green-restart :name 'continue :cl saved
                                              :kont (lambda (args) (declare (ignore args)) (step* (funcall k nil)))))
          (gth-cleanups th))
    (%g-signal c)))

(defun %g-i-check-type-store (args k)
  "The failure arm of CHECK-TYPE (a compiled function that would establish STORE-VALUE on the
   host's stack): signal here, and answer the value a STORE-VALUE restart supplies."
  (destructuring-bind (place value type type-string) args
    (let* ((th *th*) (saved (gth-cleanups th))
           (c (make-condition 'simple-type-error
                              :datum value :expected-type type
                              :format-control "The value of ~S is ~S, which is not ~:[of type ~S~;~:*~A~]."
                              :format-arguments (list place value type-string type))))
      (push (list :restarts (make-green-restart :name 'store-value :cl saved
                                                :kont (lambda (a) (step* (funcall k (car a))))))
            (gth-cleanups th))
      (%g-signal c))))

(defun %g-i-invoke-restart (args k)
  (let ((r (and (or (symbolp (car args)) (green-restart-p (car args)))
                (%g-find-green-restart (car args) nil))))
    (cond (r (%g-invoke-restart r (cdr args) k))
          (t (%g-host #'invoke-restart args k)))))

(defun %g-i-find-restart (args k)
  (let ((r (%g-find-green-restart (car args) (cadr args))))
    (if r (step* (funcall k r)) (%g-host #'find-restart args k))))

(defun %g-i-compute-restarts (args k)
  (step* (funcall k (append (%g-green-restarts) (apply #'compute-restarts args)))))

(defun %g-i-restart-name (args k)
  (if (green-restart-p (car args))
      (step* (funcall k (gr-name (car args))))
      (%g-host #'restart-name args k)))

(defmacro %g-restart-function (name host-fn takes-value)
  "The intercept of the standard function NAME that invokes the restart of that name."
  `(lambda (args k)
     (let ((r (%g-find-green-restart ',name nil)))
       (if r
           (%g-invoke-restart r ,(if takes-value '(list (car args)) 'nil) k)
           (%g-host ,host-fn args k)))))

(defvar *g-intercepts* nil)
(defun %g-intercepts ()
  (or *g-intercepts*
      (let ((h (make-hash-table :test 'eq)))
        (loop for (f . g) in
              (list (cons #'signal #'%g-i-signal)
                    (cons #'dotcl.cil-compiler::%check-type-store #'%g-i-check-type-store)
                    (cons #'warn #'%g-i-warn)
                    (cons #'cerror #'%g-i-cerror)
                    (cons #'invoke-restart #'%g-i-invoke-restart)
                    (cons #'find-restart #'%g-i-find-restart)
                    (cons #'compute-restarts #'%g-i-compute-restarts)
                    (cons #'restart-name #'%g-i-restart-name)
                    (cons #'abort (%g-restart-function abort #'abort nil))
                    (cons #'continue (%g-restart-function continue #'continue nil))
                    (cons #'muffle-warning (%g-restart-function muffle-warning #'muffle-warning nil))
                    (cons #'use-value (%g-restart-function use-value #'use-value t))
                    (cons #'store-value (%g-restart-function store-value #'store-value t)))
              do (setf (gethash f h) g))
        (setq *g-intercepts* h))))

;;; --- waiting, scheduler ---------------------------------------------

(defvar *g-lock* (dotcl:make-lock "dotcl-async scheduler"))
(defvar *g-queue* nil "Items (thread . producer), oldest first.")
(defvar *g-running* nil "True while some thread of the host runs the scheduler.")

(defun %g-await (promise k)
  "Wait for PROMISE in the current green thread: store the continuation, give the host back."
  (if (not (thenable-p promise))
      (step* (funcall k promise))
      (let ((th *th*))
        (%g-switch-out th)
        (then promise
              (lambda (v) (unless (gth-done th) (%g-enqueue th (lambda () (funcall k v)))))
              (lambda (r) (unless (gth-done th)
                            (%g-enqueue th (lambda () (%g-signal (make-condition 'async-rejected :reason r)))))))
        *gyield*)))

(defun %g-finish (th state value)
  (setf (gth-done th) t)
  (let ((p (computation-promise (gth-comp th))))
    (if (eq state :fulfilled) (resolve p (%g-1 value)) (reject p value)))
  *gdone*)

(defun %g-enqueue (th producer)
  (dotcl:acquire-lock *g-lock*)
  (setq *g-queue* (nconc *g-queue* (list (cons th producer))))
  (dotcl:release-lock *g-lock*)
  (%resume-computation (gth-comp th)))

(defun %g-drive (s)
  (loop
    (let ((err nil))
      (setq s (handler-case (loop (if (functionp s) (setq s (funcall s)) (return s)))
                (error (c) (setq err c) nil)))
      (if err (setq s (%g-signal err)) (return s)))))

(defun %g-run-item (item)
  (let* ((th (car item)) (*th* th) (*computation* (gth-comp th)))
    ;; A killed thread runs only its kill item and, while it unwinds, what it waits for.
    (when (and (not (gth-done th))
               (or (null (gth-killed th))
                   (eq (gth-killed th) :unwinding)
                   (eq (cdr item) (gth-kill-fn th))))
      (%g-switch-in th)
      (%g-drive (funcall (cdr item))))))

(defun %resume-computation (computation)
  "Run the green threads that can run, until none can. The host calls it from a promise
   callback after the callback queued the continuation of COMPUTATION; it returns at once
   when some other code already runs the scheduler (that code takes the queue on)."
  (declare (ignore computation))
  (loop
    (let ((item nil))
      (dotcl:acquire-lock *g-lock*)
      (when (and (not *g-running*) *g-queue*)
        (setq item (pop *g-queue*) *g-running* t))
      (dotcl:release-lock *g-lock*)
      (unless item (return))
      (unwind-protect (%g-run-item item)
        (dotcl:acquire-lock *g-lock*)
        (setq *g-running* nil)
        (dotcl:release-lock *g-lock*)))))

(defun %kill-computation (computation)
  "Kill the :green COMPUTATION: it unwinds through its cleanup forms (which may wait), then its
   promise is rejected with COMPUTATION-KILLED. Takes effect when the computation next waits or
   is next scheduled; NIL for a computation that is finished, killed already, or not green."
  (let ((th (computation-thread computation)))
    (when (and th (not (gth-done th)) (null (gth-killed th)))
      (setf (gth-killed th) t)
      (let ((fn (lambda ()
                  (setf (gth-killed th) :unwinding)
                  (%g-unwind-to nil (lambda () (%g-finish th :rejected (make-condition 'computation-killed)))))))
        (setf (gth-kill-fn th) fn)
        (%g-enqueue th fn))
      t)))

(defun %green-start (function args promise)
  (let* ((c (make-computation :backend :green :promise promise))
         (th (%make-gth :comp c)))
    (setf (computation-thread c) th)
    (setf (%promise-computation promise) c)
    (%g-enqueue th (lambda () (%g-call function args (lambda (v) (%g-finish th :fulfilled v)))))))
