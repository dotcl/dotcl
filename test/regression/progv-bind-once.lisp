;;; PROGV binds all its variables on one fetch of the binding stack and gives them all back by returning to the
;;; depth it started at: values, missing and extra values, bad lists and symbols, constants, exits through
;;; THROW / RETURN-FROM / an error, a nested PROGV, the same symbol twice, and a thread.

(require "dotcl-thread")
(defvar *pb-a* :a0) (defvar *pb-b* :b0) (defvar *pb-c* :c0) (defvar *pb-d* :d0)
(defun pb-state () (list (if (boundp '*pb-a*) *pb-a* :unbound) (if (boundp '*pb-b*) *pb-b* :unbound)
                         (if (boundp '*pb-c*) *pb-c* :unbound) (if (boundp '*pb-d*) *pb-d* :unbound)))

(deftest progv-bind-once.values
  (list (progv '(*pb-a* *pb-b*) '(1 2) (pb-state))
        (progv '() '() (pb-state))
        (progv '(*pb-a*) '(7) (pb-state))
        (progv '(*pb-a* *pb-b* *pb-c* *pb-d*) '(1 2 3 4) (pb-state))
        (pb-state))
  ((1 2 :c0 :d0) (:a0 :b0 :c0 :d0) (7 :b0 :c0 :d0) (1 2 3 4) (:a0 :b0 :c0 :d0)))

(deftest progv-bind-once.short-and-long-value-lists
  (list (progv '(*pb-a* *pb-b* *pb-c*) '(1) (pb-state))
        (progv '(*pb-a*) '(1 2 3) (pb-state))
        (progv '(*pb-a* *pb-b*) '() (pb-state))
        (pb-state))
  ((1 :unbound :unbound :d0) (1 :b0 :c0 :d0) (:unbound :unbound :c0 :d0) (:a0 :b0 :c0 :d0)))

(deftest progv-bind-once.errors-bind-nothing
  (list (handler-case (progv '(*pb-a* 5) '(1 2) :no) (type-error () (pb-state)))
        (handler-case (progv '(*pb-a* nil) '(1 2) :no) (error () (pb-state)))
        (handler-case (progv '(*pb-a* t) '(1 2) :no) (error () (pb-state)))
        (handler-case (progv '(*pb-a* :kw) '(1 2) :no) (error () (pb-state)))
        (handler-case (progv '(*pb-a* . *pb-b*) '(1 2) :no) (error () (pb-state)))
        (handler-case (progv '(*pb-a* *pb-b*) '(1 . 2) :no) (error () (pb-state)))
        (pb-state))
  ((:a0 :b0 :c0 :d0) (:a0 :b0 :c0 :d0) (:a0 :b0 :c0 :d0) (:a0 :b0 :c0 :d0) (:a0 :b0 :c0 :d0)
   (:a0 :b0 :c0 :d0) (:a0 :b0 :c0 :d0)))

(deftest progv-bind-once.exits
  (list (catch 'out (progv '(*pb-a* *pb-b*) '(1 2) (throw 'out (pb-state))))
        (pb-state)
        (block b (progv '(*pb-a* *pb-b* *pb-c*) '(1 2 3) (return-from b (pb-state))))
        (pb-state)
        (handler-case (progv '(*pb-a* *pb-b*) '(1 2) (error "x")) (error () (pb-state)))
        (pb-state))
  ((1 2 :c0 :d0) (:a0 :b0 :c0 :d0) (1 2 3 :d0) (:a0 :b0 :c0 :d0) (:a0 :b0 :c0 :d0) (:a0 :b0 :c0 :d0)))

(deftest progv-bind-once.nested-and-duplicates
  (list (progv '(*pb-a* *pb-b*) '(1 2)
          (list (pb-state)
                (progv '(*pb-b* *pb-c*) '(20 30) (pb-state))
                (catch 'x (progv '(*pb-a*) '(100) (progv '(*pb-a*) '(200) (throw 'x (pb-state)))))
                (pb-state)))
        (progv '(*pb-a* *pb-a*) '(1 2) (pb-state))
        (let ((*pb-a* :outer)) (progv '(*pb-a* *pb-a*) '(1 2) *pb-a*))
        (pb-state))
  (((1 2 :c0 :d0) (1 20 30 :d0) (200 2 :c0 :d0) (1 2 :c0 :d0)) (2 :b0 :c0 :d0) 2 (:a0 :b0 :c0 :d0)))

(deftest progv-bind-once.thread
  (list (let ((th (dotcl-thread:make-thread (lambda () (progv '(*pb-a* *pb-b*) '(1 2) (catch 'z (progv '(*pb-c*) '(3) (throw 'z nil))) (pb-state))))))
          (dotcl-thread:thread-join th))
        (pb-state))
  ((1 2 :c0 :d0) (:a0 :b0 :c0 :d0)))
