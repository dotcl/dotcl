;;; contrib/dotcl-async: promises and computations that can wait (ASYNC-FUNCTION, ASYNC, AWAIT,
;;; AWAIT-ALL, CAN-AWAIT-P). The tests that start threads run only where :THREAD-SUPPORT is a feature.

(require "dotcl-async")

(defun %aa-wait (promise &optional (ms 5000))
  "Poll until PROMISE is settled; its (state . value)."
  (loop repeat (/ ms 5)
        until (not (eq (dotcl-async:promise-state promise) :pending))
        do (sleep 0.005))
  (cons (dotcl-async:promise-state promise) (dotcl-async:promise-value promise)))

(defmacro %aa-threads (&body body)
  `(if (find :thread-support *features*) (progn ,@body) :no-threads))

(defun %aa-thread-expected (x) (if (find :thread-support *features*) x :no-threads))

(defvar *aa-special* :global)

(defclass aa-thenable ()
  ((value :initarg :value :reader aa-value)))
(defmethod dotcl-async:then ((x aa-thenable) on-fulfilled on-rejected)
  (declare (ignore on-rejected))
  (funcall on-fulfilled (aa-value x)))

(deftest async-api.outside-a-computation
  (list (dotcl-async:can-await-p)
        (handler-case (dotcl-async:await (dotcl-async:make-promise))
          (dotcl-async:cannot-await () :cannot-await))
        (handler-case (dotcl-async:await 5) (dotcl-async:cannot-await () :cannot-await)))
  (nil :cannot-await :cannot-await))

(deftest async-api.promise-states
  (let ((p (dotcl-async:make-promise)) (q (dotcl-async:make-promise)) (r (dotcl-async:make-promise)) (seen nil))
    (dotcl-async:then p (lambda (v) (push (list :ok v) seen)) (lambda (e) (push (list :err e) seen)))
    (dotcl-async:resolve p 1)
    (dotcl-async:resolve p 2)                ; a settled promise stays as it is
    (dotcl-async:reject q :why)
    (dotcl-async:then q (lambda (v) (push (list :ok v) seen)) (lambda (e) (push (list :err e) seen)))
    (list (dotcl-async:promise-state p) (dotcl-async:promise-value p)
          (dotcl-async:promise-state q) (dotcl-async:promise-value q)
          (dotcl-async:promise-state r)
          (reverse seen)))
  (:fulfilled 1 :rejected :why :pending ((:ok 1) (:err :why))))

(deftest async-api.async-function-value-and-error
  (%aa-threads
    (let* ((f (dotcl-async:async-function (lambda (a b) (+ a b))))
           (p (funcall f 3 4))
           (q (dotcl-async:async (lambda () (error "boom"))))
           (h (dotcl-async:async (lambda () (handler-case (error "x") (error () :handled)))))
           (a (%aa-wait p)) (b (%aa-wait q)) (c (%aa-wait h)))
      (list a (car b) (typep (cdr b) 'simple-error) c)))
  #.(%aa-thread-expected '((:fulfilled . 7) :rejected t (:fulfilled . :handled))))

(deftest async-api.await-values-and-rejection
  (%aa-threads
    (let* ((p (dotcl-async:make-promise)) (q (dotcl-async:make-promise))
           (a (dotcl-async:async (lambda () (list (dotcl-async:can-await-p) (dotcl-async:await p) (dotcl-async:await 9)))))
           (b (dotcl-async:async (lambda ()
                                   (handler-case (dotcl-async:await q)
                                     (dotcl-async:async-rejected (e) (list :rejected (dotcl-async:async-rejected-reason e))))))))
      (sleep 0.05)
      (dotcl-async:resolve p :v) (dotcl-async:reject q :r)
      (list (%aa-wait a) (%aa-wait b))))
  #.(%aa-thread-expected '((:fulfilled t :v 9) (:fulfilled :rejected :r))))

(deftest async-api.await-all-order-and-first-rejection
  (%aa-threads
    (let* ((ps (list (dotcl-async:make-promise) (dotcl-async:make-promise) (dotcl-async:make-promise)))
           (a (dotcl-async:async (lambda () (dotcl-async:await-all ps))))
           (qs (list (dotcl-async:make-promise) (dotcl-async:make-promise)))
           (b (dotcl-async:async (lambda () (handler-case (dotcl-async:await-all qs)
                                              (dotcl-async:async-rejected (e) (list :first-rejection (dotcl-async:async-rejected-reason e)))))))
           (c (dotcl-async:async (lambda () (dotcl-async:await-all nil)))))
      (sleep 0.05)
      (dotcl-async:resolve (third ps) 3) (dotcl-async:resolve (first ps) 1) (dotcl-async:resolve (second ps) 2)
      (dotcl-async:reject (second qs) :bad)
      (list (%aa-wait a) (%aa-wait b) (%aa-wait c))))
  #.(%aa-thread-expected '((:fulfilled 1 2 3) (:fulfilled :first-rejection :bad) (:fulfilled))))

(deftest async-api.computations-wait-for-each-other
  (%aa-threads
    (let* ((gate (dotcl-async:make-promise))
           (first (dotcl-async:async (lambda () (list :first (dotcl-async:await gate)))))
           (second (dotcl-async:async (lambda () (list :second (dotcl-async:await first))))))
      (sleep 0.05)
      (let ((before (dotcl-async:promise-state second)))
        (dotcl-async:resolve gate :go)
        (list before (%aa-wait second)))))
  #.(%aa-thread-expected '(:pending (:fulfilled . (:second (:first :go))))))

(deftest async-api.dynamic-bindings
  (%aa-threads
    (let* ((p (dotcl-async:make-promise))
           (a (let ((*aa-special* :caller))
                (dotcl-async:async (lambda () (let ((*aa-special* :inside-a)) (dotcl-async:await p) *aa-special*)))))
           (b (dotcl-async:async (lambda () (dotcl-async:await p) *aa-special*))))
      (sleep 0.05)
      (dotcl-async:resolve p t)
      (list (%aa-wait a) (%aa-wait b) *aa-special*)))
  #.(%aa-thread-expected '((:fulfilled . :inside-a) (:fulfilled . :global) :global)))

(deftest async-api.then-protocol-of-a-user-class
  (%aa-threads
    (let ((a (dotcl-async:async (lambda () (list (dotcl-async:await (make-instance 'aa-thenable :value 5))
                                                 (dotcl-async:await (list 1 2)))))))
      (%aa-wait a)))
  #.(%aa-thread-expected '(:fulfilled . (5 (1 2)))))

(deftest async-api.run-to-completion-backend
  (let ((dotcl-async::*backend* :run-to-completion))
    (let* ((pending (dotcl-async:make-promise))
           (settled (dotcl-async:resolve (dotcl-async:make-promise) 7))
           (a (dotcl-async:async (lambda () (list (dotcl-async:can-await-p) (dotcl-async:await settled)))))
           (b (dotcl-async:async (lambda () (dotcl-async:await pending))))
           (c (dotcl-async:async (lambda () 11)))
           (d (dotcl-async:async (lambda () (error "x")))))
      (list (dotcl-async:promise-state a) (dotcl-async:promise-value a)
            (dotcl-async:promise-state b) (type-of (dotcl-async:promise-value b))
            (dotcl-async:promise-state c) (dotcl-async:promise-value c)
            (dotcl-async:promise-state d))))
  (:fulfilled (nil 7) :rejected dotcl-async:cannot-await :fulfilled 11 :rejected))
