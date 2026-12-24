;;; A variable declared (DOUBLE-FLOAT LO HI) and bound to a native double (here by MULTIPLE-VALUE-BIND of a VALUES form,
;;; opticl's affine transform) is range-checked on the raw double: it was boxed for the check on every binding, two boxes a pixel.
;;; A value out of range, or a NaN, still signals the type error.

(defun %dr-bytes (thunk)
  (funcall thunk)
  (min-allocated-bytes-logged thunk 3))

(defun %dr-run (n)
  (declare (type fixnum n))
  (let ((s 0d0) (a (make-array 3 :element-type 'double-float :initial-element 1d0)))
    (declare (type double-float s))
    (dotimes (i n)
      (multiple-value-bind (y x) (values (+ (* (aref a 0) 2d0) 1d0) (+ (* (aref a 1) 3d0) 1d0))
        (declare (type (double-float -1000000d0 1000000d0) y x))
        (incf s (+ y x))))
    s))

(deftest-compiled-only double-range-binding.no-allocation
  (< (%dr-bytes (lambda () (%dr-run 100000))) 100000)
  t)

(deftest double-range-binding.value
  (%dr-run 10)
  70.0d0)

(defun %dr-bind (v)
  (declare (type double-float v))
  (multiple-value-bind (y x) (values (* v 1d0) (+ v 0d0))
    (declare (type (double-float -1000000d0 1000000d0) y x))
    (+ y x)))

(defun %dr-bind-let (v)
  (declare (type double-float v))
  (let ((y (* v 1d0)))
    (declare (type (double-float -1d0 1d0) y))
    y))

(deftest double-range-binding.bounds
  (list (%dr-bind 1000000d0) (%dr-bind -1000000d0) (%dr-bind 0d0) (%dr-bind-let 1d0) (%dr-bind-let -1d0))
  (2000000.0d0 -2000000.0d0 0.0d0 1.0d0 -1.0d0))

(deftest-compiled-only double-range-binding.out-of-range-signals
  (list (handler-case (%dr-bind 1000000.5d0) (type-error () :type-error))
        (handler-case (%dr-bind -1000001d0) (type-error () :type-error))
        (handler-case (%dr-bind-let 1.5d0) (type-error () :type-error))
        (handler-case (%dr-bind-let (- 0d0 1.0000001d0)) (type-error () :type-error)))
  (:type-error :type-error :type-error :type-error))
