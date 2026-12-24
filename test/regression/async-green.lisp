;;; contrib/dotcl-async, the :green backend: the closures are interpreted closures made by the
;;; tree-walk interpreter, so the tests are the same compiled, interpreted and emit-free. The
;;; promises are settled from the test body, which runs the computations to their next wait.

(require "dotcl-async")

(defvar *ag-x* :global)
(defvar *ag-log* nil)
(defvar *ag-p* nil)
(defvar *ag-q* nil)

(defun ag-note (x) (push x *ag-log*) x)

(defmacro ag-closure (&body body)
  `(dotcl.cil-compiler::%mini-eval '(lambda () ,@body) nil))

(defun ag-run (f &rest args)
  (let ((dotcl-async::*backend* :green)) (apply #'dotcl-async:async f args)))

(defun ag-st (p)
  (list (dotcl-async:promise-state p)
        (let ((v (dotcl-async:promise-value p))) (if (typep v 'condition) (type-of v) v))))

(deftest async-green.choose-backend
  (list (dotcl-async::choose-backend #'car t)
        (let ((dotcl-async::*backend* :auto)) (dotcl-async::choose-backend (ag-closure 1) nil))
        (let ((dotcl-async::*backend* :auto)) (dotcl-async::choose-backend #'car nil))
        (let ((dotcl-async::*backend* :green)) (dotcl-async::choose-backend #'car t))
        (let ((dotcl-async::*backend* :green)) (dotcl-async::choose-backend (ag-closure 1) t)))
  (:os-thread :green :run-to-completion :run-to-completion :green))

(deftest async-green.await-values-in-order
  (let* ((*ag-p* (dotcl-async:make-promise)) (*ag-q* (dotcl-async:make-promise))
         (a (ag-run (ag-closure (list (dotcl-async:can-await-p) (dotcl-async:await *ag-p*) (dotcl-async:await 9)))))
         (b (ag-run (ag-closure (dotcl-async:await *ag-q*))))
         (before (list (ag-st a) (ag-st b))))
    (dotcl-async:resolve *ag-q* :q)
    (let ((mid (list (ag-st a) (ag-st b))))
      (dotcl-async:resolve *ag-p* :p)
      (list before mid (ag-st a))))
  (((:pending nil) (:pending nil))
   ((:pending nil) (:fulfilled :q))
   (:fulfilled (t :p 9))))

(deftest async-green.dynamic-bindings-per-thread
  (let* ((*ag-p* (dotcl-async:make-promise)) (*ag-log* nil)
         (a (ag-run (ag-closure (let ((*ag-x* :a)) (dotcl-async:await *ag-p*) *ag-x*))))
         (b (ag-run (ag-closure (dotcl-async:await *ag-p*) *ag-x*)))
         (c (ag-run (ag-closure (let ((*ag-x* :c)) (dotcl-async:await *ag-p*) (setq *ag-x* :c2) *ag-x*)))))
    (list (symbol-value '*ag-x*)
          (progn (dotcl-async:resolve *ag-p* t) (list (ag-st a) (ag-st b) (ag-st c)))
          (symbol-value '*ag-x*)))
  (:global ((:fulfilled :a) (:fulfilled :global) (:fulfilled :c2)) :global))

(deftest async-green.unwind-protect-and-return-from
  (let* ((*ag-p* (dotcl-async:make-promise)) (*ag-log* nil)
         (a (ag-run (ag-closure (block b (unwind-protect
                                              (progn (ag-note :start) (dotcl-async:await *ag-p*)
                                                     (return-from b 1) (ag-note :not-reached))
                                           (ag-note :cleanup) (dotcl-async:await 0) (ag-note :cleanup-2)))))))
    (dotcl-async:resolve *ag-p* t)
    (list (ag-st a) (reverse *ag-log*)))
  ((:fulfilled 1) (:start :cleanup :cleanup-2)))

(deftest async-green.handlers-across-a-wait
  (let* ((*ag-p* (dotcl-async:make-promise)) (*ag-q* (dotcl-async:make-promise)) (*ag-log* nil)
         (a (ag-run (ag-closure (handler-case (progn (dotcl-async:await *ag-p*) (car 5))
                                  (error (e) (ag-note :caught) :recovered)))))
         (b (ag-run (ag-closure (handler-case
                                    (handler-bind ((error (lambda (c) (ag-note :inner))))
                                      (unwind-protect (progn (dotcl-async:await *ag-q*) (error "x"))
                                        (ag-note :uwp)))
                                  (error (e) (ag-note :outer) :done)))))
         (c (ag-run (ag-closure (handler-case (dotcl-async:await *ag-q*)
                                  (dotcl-async:async-rejected (e) (list :rej (dotcl-async:async-rejected-reason e)))))))
         (d (ag-run (ag-closure (dotcl-async:await *ag-q*)))))
    (dotcl-async:resolve *ag-p* t)
    (dotcl-async:reject *ag-q* :bad)
    (list (ag-st a) (ag-st b) (ag-st c) (ag-st d) (reverse *ag-log*)))
  ((:fulfilled :recovered) (:fulfilled :done) (:fulfilled (:rej :bad)) (:rejected dotcl-async:async-rejected)
   (:caught :inner :uwp :outer)))

(deftest async-green.unhandled-error-rejects-after-cleanups
  (let* ((*ag-log* nil)
         (a (ag-run (ag-closure (unwind-protect (error "boom") (ag-note :cleanup))))))
    (list (dotcl-async:promise-state a) (type-of (dotcl-async:promise-value a)) *ag-log*))
  (:rejected simple-error (:cleanup)))

(deftest async-green.catch-throw-tagbody-and-long-loop
  (let* ((*ag-p* (dotcl-async:make-promise))
         (a (ag-run (ag-closure (catch :c (dotcl-async:await *ag-p*) (throw :c :thrown)))))
         (b (ag-run (ag-closure (let ((i 0))
                                  (tagbody top
                                     (dotcl-async:await (dotcl-async:resolve (dotcl-async:make-promise) 1))
                                     (setq i (+ i 1))
                                     (when (< i 20000) (go top)))
                                  i)))))
    (dotcl-async:resolve *ag-p* t)
    (list (ag-st a) (ag-st b)))
  ((:fulfilled :thrown) (:fulfilled 20000)))

(deftest async-green.local-functions-and-host-calls
  (let ((a (ag-run (ag-closure (labels ((fib (n) (if (< n 2) n (+ (fib (- n 1)) (fib (- n 2))))))
                                 (flet ((twice (x) (* 2 x)))
                                   (list (fib 12) (twice 4) (mapcar #'1+ '(1 2)) (funcall #'twice 5)))))))
        (b (ag-run (ag-closure (let ((f (lambda (x) (+ x 1)))) (list (funcall f 1) (apply f '(2))))))))
    (list (ag-st a) (ag-st b)))
  ((:fulfilled (144 8 (2 3) 10)) (:fulfilled (2 3))))

(deftest async-green.wait-in-a-host-frame-is-cannot-await
  (let* ((*ag-p* (dotcl-async:make-promise))
         (a (ag-run (ag-closure (handler-case (mapcar (lambda (x) (dotcl-async:await *ag-p*)) '(1))
                                  (dotcl-async:cannot-await () :cannot-await))))))
    (ag-st a))
  (:fulfilled :cannot-await))

;; A lambda is a compiled function only where the build can emit code; on the emit-free build every
;; closure is interpreted, so :AUTO / :GREEN run it as a green computation there.
(deftest-compiled-only async-green.compiled-function-runs-to-completion
  (let* ((p (ag-run (lambda () 5))) (q (ag-run (lambda () (dotcl-async:await (dotcl-async:make-promise))))))
    (list (ag-st p) (ag-st q)))
  ((:fulfilled 5) (:rejected dotcl-async:cannot-await)))

(deftest async-green.await-all-and-nested-computations
  (let* ((ps (list (dotcl-async:make-promise) (dotcl-async:make-promise)))
         (*ag-p* ps) (*ag-q* (dotcl-async:make-promise))
         (a (ag-run (ag-closure (dotcl-async:await-all *ag-p*))))
         (b (ag-run (ag-closure (list :after (dotcl-async:await (dotcl-async:async (ag-closure (dotcl-async:await *ag-q*)))))))))
    (dotcl-async:resolve (second ps) 2)
    (let ((mid (list (ag-st a) (ag-st b))))
      (dotcl-async:resolve (first ps) 1)
      (dotcl-async:resolve *ag-q* :inner)
      (list mid (ag-st a) (ag-st b))))
  (((:pending nil) (:pending nil)) (:fulfilled (1 2)) (:fulfilled (:after :inner))))

(deftest async-green.same-results-as-os-thread-single
  ;; An OS thread starts from the global values, so the shared state is global, not bound.
  (if (find :thread-support *features*)
      (flet ((go-with (backend)
               (let ((dotcl-async::*backend* backend))
                 (setq *ag-p* (dotcl-async:make-promise) *ag-log* nil)
                 (let* ((f (ag-closure (let ((r (handler-case (dotcl-async:await *ag-p*)
                                                  (dotcl-async:async-rejected (e) (list :rej (dotcl-async:async-rejected-reason e))))))
                                         (list r (block b (unwind-protect (return-from b :blk) (ag-note :c)))))))
                        (a (dotcl-async:async f)))
                   (sleep 0.05)
                   (dotcl-async:reject *ag-p* :why)
                   (loop repeat 200 until (not (eq (dotcl-async:promise-state a) :pending)) do (sleep 0.01))
                   (prog1 (list (ag-st a) *ag-log*) (setq *ag-p* nil *ag-log* nil))))))
        (equal (go-with :os-thread) (go-with :green)))
      t)
  t)

;;; Stage b: the whole lambda list, special parameters, multiple values.

(defvar *ag-sp* :global-sp)

(deftest async-green.lambda-list-defaults-that-wait
  (let* ((*ag-p* (dotcl-async:make-promise))
         (a (ag-run (ag-closure
                      (flet ((f (a &optional (b (dotcl-async:await *ag-p*) b-p) (c (list a b)) &rest r
                                 &key (k (* 2 a) k-p) ((:z zed) :zdef) &allow-other-keys &aux (aux (list b c)))
                               (list a b b-p c r k k-p zed aux)))
                        (list (f 1 :w) (f 1) (f 1 2 3 :k 5 :z 6 :q 7)))))))
    (let ((before (ag-st a)))
      (dotcl-async:resolve *ag-p* :waited)
      (list before (ag-st a))))
  ((:pending nil)
   (:fulfilled ((1 :w t (1 :w) nil 2 nil :zdef (:w (1 :w)))
                (1 :waited nil (1 :waited) nil 2 nil :zdef (:waited (1 :waited)))
                (1 2 t 3 (:k 5 :z 6 :q 7) 5 t 6 (2 3))))))

(deftest async-green.lambda-list-results
  (let* ((a (ag-run (ag-closure
                      (flet ((f (a &optional (b 10 b-p) &key (k (* 2 a) k-p) ((:z zed) :zdef) &aux (aux (list a b)))
                               (list a b b-p k k-p zed aux)))
                        (list (f 1) (f 1 2 :k 5 :z 6))))))
         (b (ag-run (ag-closure (flet ((g (a b) (list a b))) (g 1)))))
         (c (ag-run (ag-closure (flet ((g (&key a) (list a))) (g :b 1))))))
    (list (ag-st a) (ag-st b) (ag-st c)))
  ((:fulfilled ((1 10 nil 2 nil :zdef (1 10)) (1 2 t 5 t 6 (1 2))))
   (:rejected program-error)
   (:rejected program-error)))

(deftest async-green.special-lambda-parameter-across-a-wait
  (let* ((*ag-p* (dotcl-async:make-promise))
         (a (ag-run (ag-closure
                      (labels ((f (*ag-sp*) (dotcl-async:await *ag-p*) (g))
                             (g () *ag-sp*))
                        (list (f :bound) *ag-sp*)))))
         (b (ag-run (ag-closure (dotcl-async:await *ag-p*) *ag-sp*))))
    (list (symbol-value '*ag-sp*)
          (progn (dotcl-async:resolve *ag-p* t) (list (ag-st a) (ag-st b)))
          (symbol-value '*ag-sp*)))
  (:global-sp ((:fulfilled (:bound :global-sp)) (:fulfilled :global-sp)) :global-sp))

(deftest async-green.multiple-values
  (let* ((*ag-p* (dotcl-async:make-promise))
         (a (ag-run (ag-closure
                      (flet ((two () (dotcl-async:await *ag-p*) (values 1 2))
                             (none () (values)))
                        (list (multiple-value-list (two))
                              (multiple-value-list (none))
                              (multiple-value-bind (x y z) (two) (list x y z))
                              (multiple-value-call #'list (two) (values 3 4) (none))
                              (nth-value 1 (two))
                              (let ((v (two))) v)
                              (list (two))
                              (multiple-value-list (multiple-value-prog1 (two) (dotcl-async:await 0)))
                              (prog1 (two) :ignored)
                              (if (two) :t :nil)
                              (multiple-value-list (funcall #'two))
                              (multiple-value-list (apply #'values '(a b c)))
                              (multiple-value-list (the (values integer integer) (two)))
                              (multiple-value-list (block b (return-from b (two)))))))))
         (b (ag-run (ag-closure (values 7 8)))))
    (dotcl-async:resolve *ag-p* t)
    (list (ag-st a) (ag-st b)))
  ((:fulfilled ((1 2) nil (1 2 nil) (1 2 3 4) 2 1 (1) (1 2) 1 :t (1 2) (a b c) (1 2) (1 2)))
   (:fulfilled 7)))

(deftest async-green.global-macros-with-waits
  (let* ((*ag-p* (dotcl-async:make-promise))
         (a (ag-run (ag-closure
                      (let ((acc nil))
                        (dolist (x '(1 2 3)) (push (list x (dotcl-async:await *ag-p*)) acc))
                        (dotimes (i 2) (push (list :i i (dotcl-async:await *ag-p*)) acc))
                        (case (dotcl-async:await *ag-p*) (:v (push :case acc)))
                        (setf (car acc) (list :set (dotcl-async:await *ag-p*)))
                        (nreverse acc))))))
    (dotcl-async:resolve *ag-p* :v)
    (ag-st a))
  (:fulfilled ((1 :v) (2 :v) (3 :v) (:i 0 :v) (:i 1 :v) (:set :v))))

;;; Stage c: macrolet, symbol-macrolet, progv, eval-when, load-time-value.

(defvar *ag-v1* :g1)
(defvar *ag-v2* :g2)
(define-symbol-macro ag-global-sm (list :gsm (dotcl-async:await *ag-p*)))

(deftest async-green.macrolet-and-symbol-macrolet
  (let* ((*ag-p* (dotcl-async:make-promise))
         (a (ag-run (ag-closure
                      (macrolet ((m (x) (list 'list :m x '(dotcl-async:await *ag-p*)))
                                 (n (y) (list 'm (list 'list y))))
                        (symbol-macrolet ((s (car cell)))
                          (let ((cell (list 1)))
                            (setq s (+ s 10))
                            (flet ((f () (n s)))
                              (list (n 5) (f) s (macroexpand-1 '(m 1))))))))))
         (b (ag-run (ag-closure (list (macrolet ((h () :macro)) (h))
                                      (flet ((h () :function)) (h))
                                      (handler-case (macrolet ((e () (error "in expander"))) (e))
                                        (error () :expander-error))))))
         (c (ag-run (ag-closure ag-global-sm))))
    (dotcl-async:resolve *ag-p* :v)
    (list (ag-st a) (ag-st b) (ag-st c)))
  ((:fulfilled ((:m (5) :v) (:m (11) :v) 11 (m 1)))
   (:fulfilled (:macro :function :expander-error))
   (:fulfilled (:gsm :v))))

(deftest async-green.progv-across-a-wait
  (let* ((*ag-p* (dotcl-async:make-promise))
         (a (ag-run (ag-closure (progv '(*ag-v1* *ag-v2*) '(:p1)
                                  (dotcl-async:await *ag-p*)
                                  (list *ag-v1* (boundp '*ag-v2*))))))
         (b (ag-run (ag-closure (dotcl-async:await *ag-p*) (list *ag-v1* *ag-v2*)))))
    (list (list *ag-v1* *ag-v2*)
          (progn (dotcl-async:resolve *ag-p* t) (list (ag-st a) (ag-st b)))
          (list *ag-v1* *ag-v2*)))
  ((:g1 :g2) ((:fulfilled (:p1 nil)) (:fulfilled (:g1 :g2))) (:g1 :g2)))

(deftest async-green.eval-when-and-load-time-value
  (let* ((n 0)
         (a (ag-run (ag-closure (list (eval-when (:execute) :ran)
                                      (eval-when (:compile-toplevel) :not-ran)
                                      (let ((r nil)) (dotimes (i 3) (push (load-time-value (list :ltv)) r))
                                        (list (eq (first r) (second r)) (eq (second r) (third r)))))))))
    (incf n)
    (ag-st a))
  (:fulfilled (:ran nil (t t))))

(deftest async-green.symbol-macro-shadowed-by-let
  (let ((a (ag-run (ag-closure (symbol-macrolet ((x :macro)) (list x (let ((x :let)) x) (flet ((f (x) x)) (f :arg))))))))
    (ag-st a))
  (:fulfilled (:macro :let :arg)))

;;; Stage d: signal / warn / restarts across a wait, kill.

(deftest async-green.signal-and-warn
  (let* ((*ag-p* (dotcl-async:make-promise)) (*ag-log* nil) (*ag-q* (make-string-output-stream))
         (a (ag-run (ag-closure
                      (list (handler-bind ((condition (lambda (c) (ag-note :declined))))
                              (signal 'simple-condition :format-control "x"))
                            (handler-case (progn (dotcl-async:await *ag-p*) (signal 'simple-warning :format-control "w") :not)
                              (warning (w) :handled))
                            (handler-bind ((warning (lambda (w) (ag-note :muffling) (muffle-warning w))))
                              (warn "muffled")
                              :after)))))
         (b (ag-run (ag-closure (let ((*error-output* *ag-q*)) (list (warn "visible ~D" 1) :done))))))
    (dotcl-async:resolve *ag-p* t)
    (list (ag-st a) (reverse *ag-log*) (ag-st b)
          (string-trim '(#\Newline) (get-output-stream-string *ag-q*))))
  ((:fulfilled (nil :handled :after)) (:declined :muffling) (:fulfilled (nil :done)) "WARNING: visible 1"))

(deftest async-green.restarts-across-a-wait
  (let* ((*ag-p* (dotcl-async:make-promise)) (*ag-log* nil)
         (a (ag-run (ag-closure
                      (handler-bind ((error (lambda (c) (let ((names nil)) (dolist (r (compute-restarts)) (push (restart-name r) names))
                                                (ag-note (list :has-use-value (and (member 'use-value names) t))))
                                              (invoke-restart 'use-value 42))))
                        (list (restart-case (progn (dotcl-async:await *ag-p*) (error "boom"))
                                (use-value (v) (list :used v)))
                              (with-simple-restart (skip "skip it") (dotcl-async:await 1) (invoke-restart 'skip))
                              (handler-case (invoke-restart 'no-such-restart) (control-error () :no-restart))
                              (find-restart 'use-value))))))
         (b (ag-run (ag-closure (restart-case (dotcl-async:await *ag-p*) (r1 () :r1) (r2 () :r2))))))
    (dotcl-async:resolve *ag-p* :go)
    (list (ag-st a) (reverse *ag-log*) (ag-st b)))
  ((:fulfilled ((:used 42) nil :no-restart nil)) ((:has-use-value t)) (:fulfilled :go)))

(deftest async-green.use-value-and-continue
  (let* ((*ag-p* (dotcl-async:make-promise))
         (a (ag-run (ag-closure
                      (handler-bind ((type-error (lambda (c) (use-value 7))))
                        (restart-case (progn (dotcl-async:await *ag-p*) (error 'type-error :datum 1 :expected-type 'string))
                          (use-value (v) (list :v v)))))))
         (b (ag-run (ag-closure
                      (handler-bind ((error (lambda (c) (continue))))
                        (list (with-simple-restart (continue "go on") (cerror "continue anyway" "oops") :unreached)
                              (progn (cerror "continue anyway" "oops") :after-cerror))))))
         (c (ag-run (ag-closure (handler-case (check-type *ag-p* integer) (type-error () :type-error))))))
    (dotcl-async:resolve *ag-p* t)
    (list (ag-st a) (ag-st b) (ag-st c)))
  ((:fulfilled (:v 7)) (:fulfilled (:unreached :after-cerror)) (:fulfilled :type-error)))

(deftest async-green.kill-a-waiting-computation
  (let* ((*ag-p* (dotcl-async:make-promise)) (*ag-q* (dotcl-async:make-promise)) (*ag-log* nil)
         (a (let ((dotcl-async::*backend* :green))
              (funcall (dotcl-async:async-function
                        (ag-closure (let ((*ag-sp* :in-a))
                                      (unwind-protect (dotcl-async:await *ag-p*)
                                        (ag-note (list :cleanup *ag-sp*))
                                        (dotcl-async:await *ag-q*)
                                        (ag-note :cleanup-done))))))))
         (comp (dotcl-async::%promise-computation a)))
    (let ((before (ag-st a)))
      (list before
            (dotcl-async::%kill-computation comp)
            (ag-st a)
            (progn (dotcl-async:resolve *ag-q* t) (ag-st a))
            (progn (dotcl-async:resolve *ag-p* t) (ag-st a))
            (dotcl-async::%kill-computation comp)
            (reverse *ag-log*)
            *ag-sp*)))
  ((:pending nil) t (:pending nil) (:rejected dotcl-async::computation-killed) (:rejected dotcl-async::computation-killed)
   nil ((:cleanup :in-a) :cleanup-done) :global-sp))

;;; The same programs on :os-thread and :green must give the same result, the same log and show the
;;; same conditions to a handler-bind of the host outside the computation. The shared state is global
;;; (an OS thread starts from the global values); the promises are settled after the computation has
;;; had time to reach its first wait. Where waiting inside a compiled frame (a MAPCAR function) works
;;; on an OS thread and signals CANNOT-AWAIT on :green, the programs avoid it.

(defvar *ag-programs*
  '((await-value (dotcl-async:await *ag-p*))
    (await-many (list (dotcl-async:await *ag-p*) (dotcl-async:await 9) (dotcl-async:await *ag-p*)))
    (rejected-handled (handler-case (dotcl-async:await *ag-q*)
                        (dotcl-async:async-rejected (e) (list :rej (dotcl-async:async-rejected-reason e)))))
    (rejected-unhandled (dotcl-async:await *ag-q*))
    (special-bound-across-wait (let ((*ag-x* :a)) (dotcl-async:await *ag-p*) *ag-x*))
    (special-global-after-wait (progn (dotcl-async:await *ag-p*) *ag-x*))
    (unwind-protect-return-from (block b (unwind-protect (progn (dotcl-async:await *ag-p*) (return-from b 1)) (ag-note :c))))
    (catch-throw (catch :t (dotcl-async:await *ag-p*) (throw :t :thrown)))
    (tagbody-loop (let ((i 0)) (tagbody top (dotcl-async:await *ag-p*) (incf i) (when (< i 5) (go top))) i))
    (handler-bind-decline (handler-case (handler-bind ((error (lambda (c) (ag-note :seen))))
                                          (dotcl-async:await *ag-p*) (error "x"))
                            (error () :caught)))
    (multiple-values (multiple-value-list (progn (dotcl-async:await *ag-p*) (values 1 2 3))))
    (multiple-value-bind-await (multiple-value-bind (a b) (values (dotcl-async:await *ag-p*) 2) (list a b)))
    (labels-fib (labels ((f (n) (if (< n 2) n (+ (f (- n 1)) (f (- n 2)))))) (f 12)))
    (lambda-lists (flet ((f (a &optional (b 2) &rest r &key (c 3)) (list a b c r))) (list (f 1) (f 1 5 :c 6))))
    (dolist-await (let ((acc nil)) (dolist (x '(1 2 3)) (push (list x (dotcl-async:await *ag-p*)) acc)) (nreverse acc)))
    (dotimes-await (let ((acc 0)) (dotimes (i 4) (incf acc (if (dotcl-async:await *ag-p*) i 0))) acc))
    (signal-unhandled (list (signal 'simple-condition :format-control "x") :after))
    (warn-muffled (handler-bind ((warning #'muffle-warning)) (warn "x") :muffled))
    (restart-case-invoke (restart-case (progn (dotcl-async:await *ag-p*) (invoke-restart 'r 5)) (r (v) (list :r v))))
    (simple-restart (with-simple-restart (s "skip") (dotcl-async:await *ag-p*) (invoke-restart 's)))
    (cerror-unhandled (cerror "go" "bad"))
    (host-error-handled (handler-case (progn (dotcl-async:await *ag-p*) (car 5)) (error () :host-error)))
    (ignore-errors-await (ignore-errors (dotcl-async:await *ag-p*) (error "x")))
    (check-type-store-value (handler-bind ((type-error (lambda (c) (store-value 9))))
                              (let ((w "s")) (check-type w integer) w)))
    (funcall-lambda (funcall (lambda (x) (list x (dotcl-async:await *ag-p*))) 1))
    (funcall-apply (let ((f (lambda () (dotcl-async:await *ag-p*)))) (list (funcall f) (apply f nil))))
    (await-all (dotcl-async:await-all (list *ag-p* 5)))
    (nested-async (dotcl-async:await (dotcl-async:async (lambda () (dotcl-async:await *ag-p*)))))
    (host-functions (list (format nil "~A-~D" :x 3) (sort (list 3 1 2) #'<) (reverse '(1 2 3))))
    (symbol-macrolet-await (symbol-macrolet ((s (list :sm (dotcl-async:await *ag-p*)))) s))
    (macrolet-await (macrolet ((m () '(dotcl-async:await *ag-p*))) (list (m) (m))))
    (progv-await (progv '(*ag-x*) '(:pv) (dotcl-async:await *ag-p*) *ag-x*))
    (multiple-value-call-await (multiple-value-call #'list (values 1 2) (dotcl-async:await *ag-p*)))
    (cleanup-waits (let ((x 0)) (unwind-protect (setq x 1) (setq x (+ x (if (dotcl-async:await *ag-p*) 10 0)))) x))
    (plain-error (error "plain"))
    (arith-handled (handler-case (error 'division-by-zero) (arithmetic-error () :arith)))))

(defun ag-run-program (backend body)
  (setq *ag-p* (dotcl-async:make-promise) *ag-q* (dotcl-async:make-promise) *ag-log* nil)
  (let* ((dotcl-async::*backend* backend)
         (f (dotcl.cil-compiler::%mini-eval (list 'lambda nil body) nil))
         (seen nil)
         (a (handler-bind ((condition (lambda (c) (push (type-of c) seen))))
              (dotcl-async:async f))))
    (sleep 0.05)
    (dotcl-async:resolve *ag-p* :pv)
    (dotcl-async:reject *ag-q* :qr)
    (loop repeat 300 until (not (eq (dotcl-async:promise-state a) :pending)) do (sleep 0.01))
    (prog1 (list (ag-st a) (reverse *ag-log*) (reverse seen))
      (setq *ag-p* nil *ag-q* nil *ag-log* nil))))

(deftest async-green.differential-against-os-thread
  (if (find :thread-support *features*)
      (let ((*error-output* (make-broadcast-stream)))
        ;; A program that differs is reported with what a recurrence needs to be explained: the program
        ;; run just before it, the main thread's global value of *AG-X* right after each backend ran it
        ;; (an OS thread starts from the global values), and a second run of the OS-thread side.
        (loop for (name body) in *ag-programs*
              for previous = nil then last
              for last = name
              for os = (ag-run-program :os-thread body)
              for x-after-os = (symbol-value '*ag-x*)
              for green = (ag-run-program :green body)
              for x-after-green = (symbol-value '*ag-x*)
              unless (equal os green)
                collect (list name os green
                              (list :previous previous :global-x-after-os x-after-os
                                    :global-x-after-green x-after-green
                                    :os-thread-again (ag-run-program :os-thread body)))))
      nil)
  nil)

(deftest async-green.host-handlers-outside-the-computation
  ;; A handler-bind of the host around the call does not see what the computation signals: not on
  ;; an OS thread, which has stacks of its own, and not on :green, which signals to its own handlers.
  (if (find :thread-support *features*)
      (flet ((go-with (backend form)
               (let* ((dotcl-async::*backend* backend) (seen nil) (*error-output* (make-broadcast-stream))
                      (a (handler-bind ((condition (lambda (c) (push (type-of c) seen))))
                           (dotcl-async:async (dotcl.cil-compiler::%mini-eval (list 'lambda nil form) nil)))))
                 (loop repeat 300 until (not (eq (dotcl-async:promise-state a) :pending)) do (sleep 0.01))
                 (list (ag-st a) seen))))
        (loop for form in '((progn (signal 'simple-condition :format-control "x") :s)
                            (progn (warn "w") :w)
                            (cerror "go" "c")
                            (error "e"))
              collect (equal (go-with :os-thread form) (go-with :green form))))
      '(t t t t))
  (t t t t))

(deftest async-green.kill-waits-for-a-cleanup-that-never-ends
  ;; There is no timeout: a cleanup that waits for a promise nobody settles keeps the computation
  ;; (and its promise) pending, and a second kill does nothing.
  (let* ((*ag-p* (dotcl-async:make-promise)) (*ag-q* (dotcl-async:make-promise))
         (a (let ((dotcl-async::*backend* :green))
              (dotcl-async:async (ag-closure (unwind-protect (dotcl-async:await *ag-p*)
                                               (dotcl-async:await *ag-q*))))))
         (comp (dotcl-async::%promise-computation a)))
    (list (dotcl-async::%kill-computation comp)
          (ag-st a)
          (dotcl-async::%kill-computation comp)
          (progn (dotcl-async:resolve *ag-p* t) (ag-st a))
          (progn (dotcl-async:resolve *ag-q* :finally) (ag-st a))))
  (t (:pending nil) nil (:pending nil) (:rejected dotcl-async::computation-killed)))

;;; Stage c follow-up: the innermost binding of a name wins, function or macro; SETQ of a symbol macro.

(define-symbol-macro ag-gsm (car ag-cell))
(defvar *ag-cell* nil)
(defvar ag-cell (list :orig))
(define-symbol-macro ag-gsm2 (car *ag-cell*))

(deftest async-green.innermost-function-or-macro-binding-wins
  (let ((a (ag-run (ag-closure
                     (list (flet ((f () :fn)) (macrolet ((f () :mac)) (f)))
                           (macrolet ((f () :mac)) (flet ((f () :fn)) (f)))
                           (flet ((f () :fn1)) (macrolet ((f () :mac)) (flet ((f () :fn2)) (f))))
                           (macrolet ((f () :m1)) (flet ((f () :fn)) (macrolet ((f () :m2)) (f))))
                           (macrolet ((f () :m1)) (macrolet ((f () :m2)) (f)))
                           (labels ((f () :lab)) (macrolet ((f () :mac)) (labels ((g () (f))) (g))))
                           (macrolet ((f () :mac)) (labels ((f () :lab) (g () (f))) (g)))
                           (flet ((f () :outer)) (macrolet ((f () :mac)) (flet ((g () (f))) (g))))
                           (macrolet ((f () :mac) (g () '(f))) (flet ((f () :fn)) (list (f) (g)))))))))
    (ag-st a))
  (:fulfilled (:mac :fn :fn2 :m2 :m2 :mac :lab :mac (:fn :fn))))

(deftest async-green.setq-of-symbol-macros
  (let ((a (ag-run (ag-closure
                     (let ((cell (list 1 2)))
                       (symbol-macrolet ((first-of (car cell)))
                         (setq first-of 10)
                         (let ((first-of 99)) (setq first-of 100))    ; a variable now, hides the macro
                         (list (setq first-of (+ first-of 1)) cell))))))
        (b (ag-run (ag-closure
                     (progn (setf *ag-cell* (list :a))
                            (list (setq ag-gsm2 :b) *ag-cell*
                                  ;; a lexical symbol macro of the same name hides the global one
                                  (symbol-macrolet ((ag-gsm2 (cdr *ag-cell*))) (setq ag-gsm2 :c) *ag-cell*)
                                  ;; and a let variable too
                                  (let ((ag-gsm2 1)) (setq ag-gsm2 2) *ag-cell*)
                                  (progn (setq ag-gsm2 :d ag-gsm2 :e) *ag-cell*))))))
        (c (ag-run (ag-closure (let ((n 0) (vec (make-array 3 :initial-element 0))) (symbol-macrolet ((v (aref vec (incf n)))) (list (setq v 7) n (coerce vec 'list))))))))
    (list (ag-st a) (ag-st b) (ag-st c)))
  ((:fulfilled (11 (11 2)))
   (:fulfilled (:b (:e . :c) (:e . :c) (:e . :c) (:e . :c)))
   (:fulfilled (7 1 (0 7 0)))))
