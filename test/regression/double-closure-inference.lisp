;;; An undeclared LET variable that starts as a double-float and is only assigned double-float values
;;; (given what the variable is, by the same induction) is a native double: a Welford mean whose update
;;; reads an inner variable bound from the mean itself, an index (MOD (1+ I) N) computed past the dotimes
;;; limit, the root of a sum of squares of a structure slot read twice. The answers do not change.

(deftype %dc-vec () '(simple-array double-float (*)))

(defun %dc-bytes (thunk)
  (funcall thunk)
  (min-allocated-bytes-logged thunk 3))

(defun %dc-welford (n v)
  (declare (type fixnum n) (type %dc-vec v))
  (let ((mean 0d0) (m2 0d0))
    (dotimes (i n)
      (let* ((x (aref v (mod i 1000))) (d (- x mean)))
        (setq mean (+ mean (* d 0.5d0)))
        (setq m2 (+ m2 (* d (- x mean))))))
    (list mean m2)))

(defun %dc-index (n v)
  (declare (type fixnum n) (type %dc-vec v))
  (let ((s 0d0))
    (dotimes (i n) (incf s (aref v (mod (1+ i) 1000))))
    s))

(defun %dc-dist (n v)
  (declare (type fixnum n) (type %dc-vec v))
  (let ((s 0d0))
    (dotimes (i n)
      (let ((dx (- (aref v (mod i 1000)) 1d0)) (dy (aref v (mod (1+ i) 1000))))
        (setq s (+ s (sqrt (+ (* dx dx) (* dy dy)))))))
    s))

(defvar *%dc-v* (let ((a (make-array 1000 :element-type 'double-float)))
                  (dotimes (i 1000) (setf (aref a i) (+ 1d0 (* 0.001d0 i)))) a))

(deftest-compiled-only double-closure.no-allocation
  (list (< (%dc-bytes (lambda () (%dc-welford 600000 *%dc-v*))) 50000)
        (< (%dc-bytes (lambda () (%dc-index 600000 *%dc-v*))) 50000)
        (< (%dc-bytes (lambda () (%dc-dist 600000 *%dc-v*))) 50000))
  (t t t))

(deftest double-closure.values
  (list (%dc-welford 5000 *%dc-v*) (%dc-index 2500 *%dc-v*) (%dc-dist 3000 *%dc-v*))
  ((1.998d0 3.3286613333330792d0) 3624.2499999999995d0 4776.638785126029d0))

;;; signed zero, infinities, NaN: the same arithmetic as the generic path
(defun %dc-zero (n) (declare (type fixnum n))
  (let ((s -0d0)) (dotimes (i n) (setq s (* s 1d0))) s))
(defun %dc-zero2 (n) (declare (type fixnum n))
  (let ((s -0d0) (z -0d0)) (dotimes (i n) (setq s (+ s z))) s))
(defun %dc-inf (n zero) (declare (type fixnum n) (type double-float zero))
  (let ((s 0d0)) (dotimes (i n) (setq s (+ s (/ 1d0 zero)))) s))
(defun %dc-nan (n zero) (declare (type fixnum n) (type double-float zero))
  (let ((s 0d0)) (dotimes (i n) (setq s (+ s (/ 1d0 zero))) (setq s (- s (/ 1d0 zero)))) s))

(deftest double-closure.zero-inf-nan
  (let ((nan (%dc-nan 2 0d0)))
    (list (%dc-zero 3) (%dc-zero2 3) (%dc-inf 3 0d0) (%dc-inf 3 -0d0) (/= nan nan)))
  (-0d0 -0d0 #.(/ 1d0 0d0) #.(- (/ 1d0 0d0)) t))

;;; Not closed over doubles: the variable stays generic and the answer is the generic one.
(defun %dc-mixed (n) (declare (type fixnum n))
  (let ((s 0)) (dotimes (i n) (setq s (+ s 0.5d0))) s))
(defun %dc-int-then-double (n) (declare (type fixnum n))
  (let ((s 0d0)) (dotimes (i n) (setq s (+ s i))) s))
(defun %dc-sqrt-negative (v) (declare (type %dc-vec v))
  (let ((s 0d0)) (dotimes (i 2) (setq s (+ s (sqrt (- (aref v 0)))))) s))
(defun %dc-sqrt-square (v) (declare (type %dc-vec v))
  (let ((s 0d0)) (dotimes (i 3) (setq s (+ s (sqrt (* (aref v 0) (aref v 0)))))) s))
(defun %dc-captured (n) (declare (type fixnum n))
  (let ((s 0d0) (fs '()))
    (push (lambda () (setq s (+ s 1.5d0))) fs)
    (dotimes (i n) (funcall (car fs)))
    s))
(defun %dc-user-fn (n) (declare (type fixnum n))
  (let ((s 0d0)) (dotimes (i n) (setq s (+ s (%dc-half i)))) s))
(defun %dc-half (i) (/ i 2))

(deftest double-closure.generic-shapes
  (let ((v (make-array 1 :element-type 'double-float :initial-element 4d0)))
    (list (%dc-mixed 3) (%dc-int-then-double 4) (%dc-sqrt-negative v)
          (progn (setf (aref v 0) -3d0) (%dc-sqrt-square v))
          (%dc-captured 4) (%dc-user-fn 4)))
  (1.5d0 6d0 #C(0d0 4d0) 9d0 6d0 3d0))
