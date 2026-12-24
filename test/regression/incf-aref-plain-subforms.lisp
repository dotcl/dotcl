;;; (INCF (AREF A I) DELTA) with A and I plain variables is expanded without temporaries, so
;;; the declared type of the array reaches the typed AREF paths (it was 40 times slower than
;;; the equivalent SETF on DOUBLE-FLOAT arrays). The meaning is the same: the place's
;;; subforms are read first, then the delta runs, then the old value is read.

(defun iap-incf-double (a b x)
  (declare (type (simple-array double-float (*)) a b) (type double-float x)
           (optimize (speed 3) (safety 0)))
  (dotimes (i (length a)) (incf (aref a i) (* (aref b i) x)))
  a)

(deftest incf-aref-plain-subforms.double-array
  (let ((a (make-array 4 :element-type 'double-float :initial-element 1d0))
        (b (make-array 4 :element-type 'double-float :initial-element 0.5d0)))
    (coerce (iap-incf-double a b 4d0) 'list))
  (3d0 3d0 3d0 3d0))

(deftest incf-aref-plain-subforms.value-is-the-new-value
  (let ((a (vector 1 2 3)) (i 1)) (list (incf (aref a i) 10) (decf (aref a i) 2) (aref a i)))
  (12 10 10))

(deftest incf-aref-plain-subforms.default-delta-is-one
  (let ((a (make-array 3 :element-type 'fixnum :initial-element 5)) (i 2))
    (incf (aref a i)) (decf (aref a 0)) (coerce a 'list))
  (4 5 6))

(deftest incf-aref-plain-subforms.old-value-is-read-after-the-delta-runs
  (let ((a (vector 1)) (i 0))
    (list (incf (aref a i) (progn (setf (aref a 0) 100) 1)) (aref a 0)))
  (101 101))

;;; A store into the same element made while the delta runs is not lost.
(deftest incf-aref-plain-subforms.delta-that-stores-into-the-place
  (let ((a (vector 1 2 3)) (i 1))
    (incf (aref a i) (progn (setf (aref a i) 100) 5))
    (coerce a 'list))
  (1 105 3))

(deftest incf-aref-plain-subforms.delta-with-prog1-store
  (let ((a (vector 1 2 3)))
    (incf (aref a 0) (prog1 5 (setf (aref a 0) 50)))
    (aref a 0))
  55)

(deftest incf-aref-plain-subforms.decf-delta-that-stores
  (let ((a (vector 50 0 0)))
    (decf (aref a 0) (prog1 5 (setf (aref a 0) 1000)))
    (aref a 0))
  995)

(deftest incf-aref-plain-subforms.nested-incf-of-the-same-element
  (let ((a (vector 1 2 3)) (i 0))
    (incf (aref a i) (incf (aref a i) 1))
    (coerce a 'list))
  (4 2 3))

(defvar *iap-counts* (vector 0 0 0))

(defun iap-bump () (incf (svref *iap-counts* 1) 100) 1)

(deftest incf-aref-plain-subforms.delta-calls-a-function-that-counts-in-the-same-element
  (let ((v *iap-counts*) (i 1))
    (fill v 0)
    (list (incf (aref v i) (iap-bump)) (decf (aref v i) (iap-bump)) (coerce v 'list)))
  (101 200 (0 200 0)))

(defun iap-bump-double (a i)
  (declare (type (simple-array double-float (*)) a) (type fixnum i))
  (setf (aref a i) (+ (aref a i) 100d0))
  1d0)

(defun iap-incf-double-call (a i)
  (declare (type (simple-array double-float (*)) a) (type fixnum i))
  (incf (aref a i) (iap-bump-double a i))
  (aref a i))

(deftest incf-aref-plain-subforms.typed-array-delta-calls-a-function-that-stores
  (iap-incf-double-call (make-array 2 :element-type 'double-float :initial-element 0d0) 1)
  101d0)

;;; A delta that changes the variables of the place: the store goes to the old subscript and the
;;; old array.
(deftest incf-aref-plain-subforms.delta-replaces-the-array-variable
  (let* ((a (vector 0 0)) (old a) (b (vector 10 10)))
    (incf (aref a 0) (progn (setq a b) 1))
    (list (coerce old 'list) (coerce b 'list)))
  ((1 0) (10 10)))

(deftest incf-aref-plain-subforms.subscript-is-read-before-the-delta-runs
  (let ((a (vector 0 0 0)) (i 0))
    (incf (aref a i) (progn (incf i) 5))
    (list (coerce a 'list) i))
  ((5 0 0) 1))

(deftest incf-aref-plain-subforms.two-dimensional
  (let ((m (make-array '(2 2) :initial-element 1)) (i 1) (j 0))
    (incf (aref m i j) 4)
    (list (aref m 1 0) (aref m 0 0)))
  (5 1))

(deftest incf-aref-plain-subforms.adjustable-and-fill-pointer-vectors
  (let ((v (make-array 3 :adjustable t :fill-pointer 2 :initial-element 0)) (i 1))
    (incf (aref v i) 7) (list (aref v 1) (length v)))
  (7 2))

(deftest incf-aref-plain-subforms.symbol-macro-subscript-is-evaluated-once
  (let ((a (vector 0 0 0)) (n 0))
    (symbol-macrolet ((i (prog1 n (incf n))))
      (incf (aref a i) 1))
    (list (coerce a 'list) n))
  ((1 0 0) 1))

(deftest incf-aref-plain-subforms.non-plain-subscript-evaluated-once
  (let ((a (vector 0 0 0)) (n 0))
    (incf (aref a (prog1 n (incf n))) 1)
    (list (coerce a 'list) n))
  ((1 0 0) 1))

(deftest incf-aref-plain-subforms.bounds-error-is-signalled
  (handler-case (let ((a (vector 1)) (i 5)) (incf (aref a i)) :no-error) (error () :error))
  :error)
