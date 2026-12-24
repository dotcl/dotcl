;;; (LENGTH V) bound to a FIXNUM variable, with V's element buffer hoisted: the buffer's
;;; length is read raw on the fast arm; a non-simple V takes the slow arm and its own length.

(defun lhb-sum (v)
  (declare (type (simple-array double-float (*)) v) (optimize (speed 3) (safety 0)))
  (let ((n (length v)) (s 0.0d0))
    (declare (type fixnum n) (type double-float s))
    (dotimes (i n) (declare (type fixnum i)) (incf s (aref v i)))
    (values s n)))

(defun lhb-sum-vec (v)
  (declare (type (vector double-float) v) (optimize (speed 3) (safety 0)))
  (let ((n (length v)) (s 0.0d0))
    (declare (type fixnum n) (type double-float s))
    (dotimes (i n) (declare (type fixnum i)) (incf s (aref v i)))
    (values s n)))

(defun lhb-int (v)
  (declare (type (simple-array (signed-byte 32) (*)) v) (optimize (speed 3) (safety 0)))
  (let ((n (length v))) (declare (type fixnum n)) (+ n (length v))))

(deftest length-hoisted-buffer.simple
  (multiple-value-list (lhb-sum (make-array 5 :element-type 'double-float :initial-element 2d0)))
  (10d0 5))
(deftest length-hoisted-buffer.empty
  (multiple-value-list (lhb-sum (make-array 0 :element-type 'double-float)))
  (0d0 0))
(deftest length-hoisted-buffer.fill-pointer
  (let ((v (make-array 8 :element-type 'double-float :initial-element 1d0 :fill-pointer 3)))
    (multiple-value-list (lhb-sum-vec v)))
  (3d0 3))
(deftest length-hoisted-buffer.adjustable
  (let ((v (make-array 4 :element-type 'double-float :initial-element 1d0 :adjustable t)))
    (multiple-value-list (lhb-sum-vec v)))
  (4d0 4))
(deftest length-hoisted-buffer.simple-through-vector-decl
  (multiple-value-list (lhb-sum-vec (make-array 6 :element-type 'double-float :initial-element 1d0)))
  (6d0 6))
(deftest length-hoisted-buffer.int32
  (lhb-int (make-array 7 :element-type '(signed-byte 32))) 14)

(deftest length-hoisted-buffer.displaced
  (let* ((base (make-array 10 :element-type 'double-float :initial-element 1d0))
         (v (make-array 4 :element-type 'double-float :displaced-to base :displaced-index-offset 2)))
    (multiple-value-list (lhb-sum-vec v)))
  (4d0 4))
(deftest length-hoisted-buffer.adjusted-before-call
  (let ((v (make-array 3 :element-type 'double-float :initial-element 1d0 :adjustable t)))
    (setf v (adjust-array v 5 :initial-element 2d0))
    (multiple-value-list (lhb-sum-vec v)))
  (7d0 5))
(deftest length-hoisted-buffer.adjusted-between-calls
  (let ((v (make-array 3 :element-type 'double-float :initial-element 1d0 :adjustable t)))
    (let ((a (multiple-value-list (lhb-sum-vec v))))
      (adjust-array v 6 :initial-element 1d0)
      (list a (multiple-value-list (lhb-sum-vec v)))))
  ((3d0 3) (6d0 6)))
