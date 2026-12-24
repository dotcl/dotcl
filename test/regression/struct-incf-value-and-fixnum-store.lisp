;;; (INCF (slot x) delta) and (DECF ...) used as a value, on a FIXNUM slot of a structure: the cell is updated in place and the
;;; new value is the value of the form. And a fixnum stored into a slot of type T. The answers are those of SBCL.

(defstruct (ivfs (:constructor make-ivfs (n m x y z))) (n 0 :type fixnum) (m 0 :type fixnum) (x 0d0 :type double-float) (y 0 :type fixnum) z)
(defstruct (ivfs-sub (:include ivfs) (:constructor make-ivfs-sub (n m x y z w))) (w 0 :type fixnum))
(defstruct (ivfs-plain (:constructor make-ivfs-plain (a b))) (a 0 :type fixnum) b)

(defun %ivfs-incf (s d) (declare (type ivfs s) (fixnum d)) (list (incf (ivfs-n s)) (incf (ivfs-n s) d) (decf (ivfs-m s) d) (decf (ivfs-m s)) (ivfs-n s) (ivfs-m s)))
(defun %ivfs-incf-untyped (s d) (list (incf (ivfs-n s) d) (decf (ivfs-y s) 2) (incf (ivfs-y s))))
(defun %ivfs-incf-const (s) (declare (type ivfs s)) (list (incf (ivfs-n s) 5) (incf (ivfs-n s) -3) (decf (ivfs-n s) -7) (incf (ivfs-n s) 0)))
(defun %ivfs-plain (s) (list (incf (ivfs-plain-a s) 3) (decf (ivfs-plain-a s) 10) (incf (ivfs-plain-a s))))

(deftest struct-incf-value-and-fixnum-store.incf-decf-values
  (list (%ivfs-incf (make-ivfs 1 2 0d0 3 nil) 10) (%ivfs-incf-untyped (make-ivfs 5 6 1d0 7 'a) -4) (%ivfs-incf-const (make-ivfs 100 0 0d0 0 nil))
        (%ivfs-plain (make-ivfs-plain 1 'b)) (%ivfs-incf-untyped (make-ivfs-sub 1 2 3d0 4 5 6) 9) (%ivfs-plain (make-ivfs-plain 4611686018427387900 nil)))
  ((2 12 -8 -9 12 -9) (1 5 6) (105 102 109 109) (4 -6 -5) (10 2 3) (4611686018427387903 4611686018427387893 4611686018427387894)))

(deftest struct-incf-value-and-fixnum-store.the-slot-holds-the-new-value
  (let ((s (make-ivfs 10 20 0d0 30 nil)))
    (list (incf (ivfs-n s) 4) (ivfs-n s) (decf (ivfs-m s) 5) (ivfs-m s) (ivfs-y s) (incf (ivfs-y s) (ivfs-n s)) (ivfs-y s)))
  (14 14 15 15 30 44 44))

(deftest struct-incf-value-and-fixnum-store.delta-evaluated-once-in-order
  (let ((s (make-ivfs 0 0 0d0 0 nil)) (log nil) (k 0))
    (flet ((next () (push (incf k) log) k))
      (list (incf (ivfs-n s) (next)) (incf (ivfs-n s) (next)) (decf (ivfs-m s) (next)) (reverse log) (ivfs-n s) (ivfs-m s))))
  (1 3 -3 (1 2 3) 3 -3))

(deftest struct-incf-value-and-fixnum-store.errors
  (list (handler-case (%ivfs-incf-untyped 5 1) (type-error () :type-error))
        (handler-case (%ivfs-incf-untyped nil 1) (type-error () :type-error))
        (handler-case (%ivfs-incf-untyped (make-ivfs-plain 1 2) 1) (type-error () :type-error))
        (handler-case (%ivfs-incf-untyped (make-ivfs 1 2 3d0 4 5) 1.5) (type-error () :type-error))
        (let ((s (make-ivfs 7 7 0d0 7 nil))) (handler-case (incf (ivfs-n s) (expt 2 70)) (error () :error)) (ivfs-n s)))
  (:TYPE-ERROR :TYPE-ERROR :TYPE-ERROR :TYPE-ERROR 7))

(defun %ivfs-store (s) (declare (type ivfs s)) (list (setf (ivfs-z s) 5) (ivfs-z s) (setf (ivfs-z s) -2) (setf (ivfs-z s) 0) (ivfs-z s) (setf (ivfs-z s) 70000) (ivfs-z s)))
(defun %ivfs-store-untyped (s v) (list (setf (ivfs-z s) 9) (setf (ivfs-z s) v) (ivfs-z s)))
(deftest struct-incf-value-and-fixnum-store.fixnum-into-a-t-slot
  (list (%ivfs-store (make-ivfs 1 2 0d0 3 'old)) (%ivfs-store-untyped (make-ivfs 1 2 0d0 3 nil) 4611686018427387903) (%ivfs-store (make-ivfs-sub 1 2 3d0 4 'q 5))
        (let ((s (make-ivfs-plain 1 nil))) (list (setf (ivfs-plain-b s) 12345678) (ivfs-plain-b s)))
        (handler-case (%ivfs-store-untyped 5 1) (type-error () :type-error)))
  ((5 5 -2 0 0 70000 70000) (9 4611686018427387903 4611686018427387903) (5 5 -2 0 0 70000 70000) (12345678 12345678) :TYPE-ERROR))
