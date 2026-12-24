;;; A LET / LET* of several special variables gives each one back, in any order of exit: a normal return,
;;; an error or a non-local exit from the init form of the Kth binding, a THROW or RETURN-FROM out of the body,
;;; the same variable bound twice, a binding inside a thread, PROGV, and a reference to a special from a
;;; cleanup form.
(require "dotcl-thread")

(defvar *sbu-a* :a0) (defvar *sbu-b* :b0) (defvar *sbu-c* :c0) (defvar *sbu-d* :d0)
(defun sbu-state () (list *sbu-a* *sbu-b* *sbu-c* *sbu-d*))

(deftest special-binding-unwind.normal-return
  (list (let* ((*sbu-a* 1) (*sbu-b* 2) (*sbu-c* 3) (*sbu-d* 4)) (sbu-state))
        (sbu-state))
  ((1 2 3 4) (:a0 :b0 :c0 :d0)))

(deftest special-binding-unwind.init-of-kth-binding-signals
  (list (handler-case (let* ((*sbu-a* 1) (*sbu-b* 2) (*sbu-c* (error "boom")) (*sbu-d* 4)) (sbu-state))
          (error () (sbu-state)))
        (sbu-state)
        (handler-case (let ((*sbu-a* 1) (*sbu-b* (error "boom")) (*sbu-c* 3)) (sbu-state))
          (error () (sbu-state)))
        (sbu-state))
  ((:a0 :b0 :c0 :d0) (:a0 :b0 :c0 :d0) (:a0 :b0 :c0 :d0) (:a0 :b0 :c0 :d0)))

(deftest special-binding-unwind.init-of-kth-binding-throws
  (list (catch 'out (let* ((*sbu-a* 1) (*sbu-b* 2) (*sbu-c* (throw 'out (sbu-state))) (*sbu-d* 4)) (sbu-state)))
        (sbu-state)
        (block b (let* ((*sbu-a* 1) (*sbu-b* (return-from b (sbu-state))) (*sbu-c* 3)) :not-here))
        (sbu-state))
  ((1 2 :c0 :d0) (:a0 :b0 :c0 :d0) (1 :b0 :c0 :d0) (:a0 :b0 :c0 :d0)))

(deftest special-binding-unwind.body-exits
  (list (catch 'out (let* ((*sbu-a* 1) (*sbu-b* 2) (*sbu-c* 3)) (throw 'out (sbu-state))))
        (sbu-state)
        (block b (let* ((*sbu-a* 1) (*sbu-b* 2) (*sbu-c* 3) (*sbu-d* 4)) (return-from b (sbu-state))))
        (sbu-state)
        (tagbody (let* ((*sbu-a* 1) (*sbu-b* 2)) (go done)) done)
        (sbu-state))
  ((1 2 3 :d0) (:a0 :b0 :c0 :d0) (1 2 3 4) (:a0 :b0 :c0 :d0) nil (:a0 :b0 :c0 :d0)))

(deftest special-binding-unwind.nested-and-mixed-exits
  (list (let ((*sbu-a* :outer))
          (list (catch 'x (let* ((*sbu-a* 1) (*sbu-b* 2))
                            (let* ((*sbu-b* 20) (*sbu-c* 30))
                              (block inner (let ((*sbu-a* 100)) (return-from inner (throw 'x (sbu-state))))))))
                (sbu-state)))
        (sbu-state))
  (((100 20 30 :d0) (:outer :b0 :c0 :d0)) (:a0 :b0 :c0 :d0)))

(deftest special-binding-unwind.same-variable-bound-twice
  (list (let* ((*sbu-a* 1) (*sbu-a* (1+ *sbu-a*)) (*sbu-a* (* 10 *sbu-a*))) *sbu-a*)
        (let* ((*sbu-a* 1) (*sbu-b* *sbu-a*) (*sbu-a* 5)) (list *sbu-a* *sbu-b*))
        (sbu-state))
  (20 (5 1) (:a0 :b0 :c0 :d0)))

(deftest special-binding-unwind.in-a-thread
  (list (let ((*sbu-a* :main))
          (let ((th (dotcl-thread:make-thread (lambda () (let* ((*sbu-a* 1) (*sbu-b* 2)) (catch 'z (let ((*sbu-c* 3)) (throw 'z nil))) (sbu-state))))))
            (list (dotcl-thread:thread-join th) (sbu-state))))
        (sbu-state))
  (((1 2 :c0 :d0) (:main :b0 :c0 :d0)) (:a0 :b0 :c0 :d0)))

(deftest special-binding-unwind.progv
  (list (progv '(*sbu-a* *sbu-b* *sbu-c*) '(1 2) (list *sbu-a* *sbu-b* (boundp '*sbu-c*)))
        (sbu-state)
        (catch 'p (progv '(*sbu-a* *sbu-b*) '(1 2) (let ((*sbu-c* 3)) (throw 'p (sbu-state)))))
        (sbu-state))
  ((1 2 nil) (:a0 :b0 :c0 :d0) (1 2 3 :d0) (:a0 :b0 :c0 :d0)))

(deftest special-binding-unwind.cleanup-forms-see-the-right-values
  (let ((seen nil))
    (catch 'q
      (let* ((*sbu-a* 1) (*sbu-b* 2))
        (unwind-protect (let ((*sbu-c* 3)) (throw 'q nil))
          (push (sbu-state) seen))))
    (list seen (sbu-state)))
  (((1 2 :c0 :d0)) (:a0 :b0 :c0 :d0)))

(deftest special-binding-unwind.handler-bind-and-restarts
  (let ((seen nil))
    (list (let ((*sbu-a* 1))
            (handler-case
              (handler-bind ((error (lambda (c) (declare (ignore c))
                                      (let* ((*sbu-b* 2) (*sbu-c* 3)) (push (sbu-state) seen)))))
                (let ((*sbu-c* 30)) (error "x")))
            (error () (sbu-state))))
          seen
          (sbu-state)))
  ((1 :b0 :c0 :d0) ((1 2 3 :d0)) (:a0 :b0 :c0 :d0)))
