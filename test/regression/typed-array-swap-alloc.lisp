;;; Swapping elements of a double-float array (ROTATEF, a SETF of two places), LOGTEST of two
;;; fixnums and ROTATEF on a two-dimensional array keep their values native: no boxed double, no boxed
;;; index per step (a bit-reversal permutation allocated 100 bytes a swap).

(deftype %tsa-vec () '(simple-array double-float (*)))
(deftype %tsa-mat () '(simple-array double-float (* *)))

(defun %tsa-bytes (thunk n)
  (funcall thunk 100)
  (min-allocated-bytes-logged (lambda () (funcall thunk n)
    )))

(defvar *tsa-v* (make-array 2000 :element-type 'double-float :initial-element 1d0))
(defvar *tsa-m* (make-array '(4 2000) :element-type 'double-float :initial-element 1d0))

(defun %tsa-rotatef (n)
  (declare (type fixnum n) (optimize (speed 3) (safety 0)))
  (let ((re *tsa-v*)) (declare (type %tsa-vec re))
    (dotimes (r n) (dotimes (i 1000) (rotatef (aref re i) (aref re (- 1999 i)))))))
(defun %tsa-setf2 (n)
  (declare (type fixnum n) (optimize (speed 3) (safety 0)))
  (let ((re *tsa-v*)) (declare (type %tsa-vec re))
    (dotimes (r n) (dotimes (i 1000)
                     (let ((tmp (aref re i))) (setf (aref re i) (aref re (- 1999 i)) (aref re (- 1999 i)) tmp))))))
(defun %tsa-rotatef2d (n)
  (declare (type fixnum n) (optimize (speed 3) (safety 0)))
  (let ((m *tsa-m*)) (declare (type %tsa-mat m))
    (dotimes (r n) (dotimes (j 1000) (rotatef (aref m 1 j) (aref m 2 j))))))
(defun %tsa-logtest (n)
  (declare (type fixnum n) (optimize (speed 3) (safety 0)))
  (let ((c 0) (j 1234567)) (declare (type fixnum c j))
    (dotimes (r n) (dotimes (i 1000) (when (logtest r i) (incf c))))
    c))

(deftest-compiled-only typed-array-swap-alloc.rotatef
  (< (%tsa-bytes #'%tsa-rotatef 100) 100000) t)
(deftest-compiled-only typed-array-swap-alloc.setf-two-places
  (< (%tsa-bytes #'%tsa-setf2 100) 100000) t)
(deftest-compiled-only typed-array-swap-alloc.rotatef-2d
  (< (%tsa-bytes #'%tsa-rotatef2d 100) 100000) t)
(deftest-compiled-only typed-array-swap-alloc.logtest
  (< (%tsa-bytes #'%tsa-logtest 100) 100000) t)

(deftest typed-array-swap.values
  (let ((v (make-array 5 :element-type 'double-float :initial-contents '(1d0 2d0 3d0 4d0 5d0)))
        (m (make-array '(2 2) :element-type 'double-float :initial-contents '((1d0 2d0) (3d0 4d0)))))
    (declare (type %tsa-vec v) (type %tsa-mat m))
    (rotatef (aref v 0) (aref v (- 4 0)))
    (rotatef (aref v 1) (aref v 2) (aref v 3))
    (rotatef (aref m 0 1) (aref m 1 0))
    (let ((old (shiftf (aref v 0) (aref v 1) 9d0)))
      (list (coerce v 'list) (aref m 0 1) (aref m 1 0) old
            (logtest 12 6) (logtest 12 3)
            (let ((a 12) (b 3)) (declare (type fixnum a b)) (logtest a b))
            (let ((a -1) (b 8)) (declare (type fixnum a b)) (logtest a b)))))
  ((3d0 9d0 4d0 2d0 1d0) 3d0 2d0 5d0 t nil nil t))
