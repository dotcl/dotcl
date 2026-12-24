;;; A LET variable declared a bounded integer type whose init is a call of unknown type is a long slot, like
;;; one declared FIXNUM: the init is checked (the declared range, TYPE-ERROR for anything else) and every
;;; assignment is native (salza2's hash chains made a Fixnum a step). And a structure variable bound in the
;;; same LET as an accumulator no longer hides the type of its slot reads from the accumulator's inference.

(defun %dr-foo (x) (+ x 1))
(defun %dr-id (x) x)

(defun %dr-bytes (thunk)
  (funcall thunk)
  (min-allocated-bytes-logged thunk 3))

(defun %dr-loop (n)
  (declare (type fixnum n))
  (let* ((h (%dr-foo 5)))
    (declare (type (integer 0 3057705) h))
    (dotimes (i n) (setf h (mod (+ (* h 109) 7) 3057706)))
    h))
(defun %dr-loop-let (n)
  (declare (type fixnum n))
  (let ((h (%dr-foo 5)))
    (declare (type (integer 0 3057705) h))
    (dotimes (i n) (setf h (mod (+ (* h 109) 7) 3057706)))
    h))

(deftest-compiled-only declared-range-init.no-allocation
  (list (< (%dr-bytes (lambda () (%dr-loop 600000))) 50000)
        (< (%dr-bytes (lambda () (%dr-loop-let 600000))) 50000))
  (t t))

(deftest declared-range-init.values
  (list (%dr-loop 0) (%dr-loop 1) (%dr-loop 1000) (%dr-loop-let 1000))
  (6 661 2487864 2487864))

(defun %dr-bound (x) (let ((h (%dr-foo x))) (declare (type (integer 0 10) h)) (setf h (+ h 1)) h))
(defun %dr-bound* (x) (let* ((h (%dr-id x))) (declare (type (integer -3 3) h)) (decf h) h))

(deftest-compiled-only declared-range-init.bounds
  (flet ((try (f x) (handler-case (funcall f x) (type-error () :type-error))))
    (list (try #'%dr-bound -1) (try #'%dr-bound 0) (try #'%dr-bound 7) (try #'%dr-bound 100) (try #'%dr-bound 11)
          (try #'%dr-bound 1.5d0) (try #'%dr-bound (expt 2 70)) (try #'%dr-bound nil)
          (try #'%dr-bound* -2) (try #'%dr-bound* 3) (try #'%dr-bound* 4) (try #'%dr-bound* -4)
          (try #'%dr-bound* most-positive-fixnum)))
  (1 2 9 :type-error :type-error :type-error :type-error :type-error -3 2 :type-error :type-error :type-error))

;;; The variable the accumulator reads is bound in the same LET and declared a structure type.
(defstruct (%dr-pt (:conc-name %dr-pt-)) (x 0d0 :type double-float) (y 0d0 :type double-float))

(defun %dr-norm (n pp)
  (declare (type fixnum n))
  (let ((s 0d0) (p pp))
    (declare (type %dr-pt p))
    (dotimes (i n)
      (setq s (+ s (sqrt (+ (* (%dr-pt-x p) (%dr-pt-x p)) (* (%dr-pt-y p) (%dr-pt-y p)))))))
    s))
(defun %dr-sum (n pp)
  (declare (type fixnum n))
  (let ((s 0d0) (p pp))
    (declare (type %dr-pt p))
    (dotimes (i n) (setq s (+ s (%dr-pt-x p))))
    s))

(deftest-compiled-only sibling-declared-let.no-allocation
  (let ((p (make-%dr-pt :x 3d0 :y 4d0)))
    (list (< (%dr-bytes (lambda () (%dr-norm 600000 p))) 50000)
          (< (%dr-bytes (lambda () (%dr-sum 600000 p))) 50000)))
  (t t))

(deftest sibling-declared-let.values
  (list (%dr-norm 4 (make-%dr-pt :x 3d0 :y 4d0))
        (%dr-norm 3 (make-%dr-pt :x -3d0 :y 0d0))
        (%dr-sum 3 (make-%dr-pt :x -0d0 :y 1d0))
        (%dr-sum 0 (make-%dr-pt :x 1d0 :y 1d0))
        (let ((r (%dr-norm 2 (make-%dr-pt :x 0d0 :y 0d0)))) r)
        (handler-case (%dr-sum 2 5) (error () :error)))
  (20d0 9d0 0d0 0d0 0d0 :error))
