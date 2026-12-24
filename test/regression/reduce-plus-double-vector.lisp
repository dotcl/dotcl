;;; (REDUCE #'+ V) over a vector of double-floats adds the raw doubles in the order REDUCE specifies, with no box
;;; per element and no call of +. Every other form of REDUCE (a :KEY, an initial value that is not a double, a
;;; function other than +, other element types) takes the general path and answers as before.

(defun %rpd-hits () (dotnet:static "DotCL.Runtime" "ReduceRawHits"))
(defun %rpd-alloc () (dotnet:static "System.GC" "GetAllocatedBytesForCurrentThread"))
(defun %rpd-vec (&rest xs) (make-array (length xs) :element-type 'double-float :initial-contents xs))
(defun %rpd-slow (&rest args) (apply #'reduce (lambda (a b) (+ a b)) args))
(defun %rpd-same (v &rest keys)
  (let ((a (apply #'reduce #'+ v keys)) (b (apply #'%rpd-slow v keys)))
    (and (eql a b) (eql (type-of a) (type-of b)))))

(defvar *rpd-order* (%rpd-vec 1d16 1d0 -1d16 1d0 3d0 -3d0 1d-16 7d15 0.1d0 0.2d0 0.3d0))

(deftest reduce-plus-double-vector.same-as-general
  (list (%rpd-same *rpd-order*)
        (%rpd-same *rpd-order* :from-end t)
        (%rpd-same *rpd-order* :start 2)
        (%rpd-same *rpd-order* :end 7)
        (%rpd-same *rpd-order* :start 1 :end 9 :from-end t)
        (%rpd-same *rpd-order* :initial-value 5d0)
        (%rpd-same *rpd-order* :initial-value -1d16 :from-end t)
        (%rpd-same *rpd-order* :initial-value 0)
        (%rpd-same *rpd-order* :initial-value 1/3)
        (%rpd-same *rpd-order* :key #'abs)
        (%rpd-same *rpd-order* :key #'1+ :from-end t :initial-value 2d0)
        (%rpd-same (%rpd-vec 5d0))
        (%rpd-same (%rpd-vec 5d0) :initial-value 1d0)
        (%rpd-same (%rpd-vec 5d0) :from-end t)
        (%rpd-same (%rpd-vec 1d308 1d308))
        (%rpd-same (%rpd-vec -0d0 -0d0 -0d0))
        (%rpd-same (%rpd-vec -0d0 -0d0) :initial-value -0d0)
        (%rpd-same (%rpd-vec 1d300 1d300 -1d300) :from-end t))
  (t t t t t t t t t t t t t t t t t t))

(deftest reduce-plus-double-vector.values
  (list (reduce #'+ (%rpd-vec 1d0 2d0 3d0))
        (reduce #'+ (%rpd-vec 1d0 2d0 3d0) :initial-value 10d0)
        (reduce #'+ (%rpd-vec 1d0 2d0 3d0) :start 1)
        (reduce #'+ (%rpd-vec 1d0 2d0 3d0) :start 1 :end 2)
        (reduce #'+ (%rpd-vec 1d0 2d0 3d0) :start 1 :end 1)
        (reduce #'+ (%rpd-vec))
        (reduce #'+ (%rpd-vec) :initial-value 4d0)
        (reduce #'+ (%rpd-vec 4d0))
        (reduce #'+ (%rpd-vec 1d0 2d0 3d0) :initial-value 1)
        (reduce #'+ (%rpd-vec 0.5d0 0.25d0) :initial-value 1/2))
  (6d0 16d0 5d0 2d0 0 0 4d0 4d0 7d0 1.25d0))

(deftest reduce-plus-double-vector.errors
  (list (handler-case (reduce #'+ (%rpd-vec 1d0 2d0) :start 3) (error () :err))
        (handler-case (reduce #'+ (%rpd-vec 1d0 2d0) :end 3) (error () :err)))
  (:err :err))

(deftest-compiled-only reduce-plus-double-vector.path
  (let ((v (%rpd-vec 1d0 2d0 3d0)) (h0 (%rpd-hits)))
    (reduce #'+ v)
    (reduce #'+ v :from-end t :start 1)
    (reduce #'+ v :initial-value 1d0)
    (let ((raw (- (%rpd-hits) h0)) (h1 (%rpd-hits)))
      (reduce #'+ v :key #'identity)
      (reduce #'+ v :initial-value 1)
      (reduce #'* v)
      (reduce (lambda (a b) (+ a b)) v)
      (reduce #'+ (make-array 3 :element-type 'single-float :initial-element 1f0))
      (reduce #'+ (vector 1d0 2d0))
      (reduce #'+ (list 1d0 2d0))
      (reduce #'+ (%rpd-vec))
      (list raw (- (%rpd-hits) h1))))
  (3 0))

;; 100000 doubles: one box per element and one per addition before, a few bytes now.
(deftest-compiled-only reduce-plus-double-vector.allocation
  (let ((v (make-array 100000 :element-type 'double-float :initial-element 1.5d0)))
    (reduce #'+ v)
    (< (min-allocated-bytes-logged (lambda () (reduce #'+ v))) 2000))
  t)
