;;; The value stored into a (SIMPLE-ARRAY FIXNUM) element is lowered to an int64 when it is a MAX / MIN of
;;; integer sums, or an IF whose arms are such: a bignum intermediate that MAX / MIN drops is dropped as
;;; before (no early error), and a bignum that is stored signals the TYPE-ERROR. The expected answers
;;; are those of SBCL (the fixnum limits are taken from MOST-POSITIVE-FIXNUM at run time).

(defun %tam-knap (weights values cap)
  (declare (type (simple-array fixnum (*)) weights values) (fixnum cap))
  (let ((dp (make-array (1+ cap) :element-type 'fixnum :initial-element 0)))
    (declare (type (simple-array fixnum (*)) dp))
    (dotimes (i (length weights))
      (let ((w (aref weights i)) (v (aref values i)))
        (declare (fixnum w v))
        (loop for c of-type fixnum from cap downto w
              do (setf (aref dp c) (max (aref dp c) (+ v (aref dp (- c w))))))))
    (aref dp cap)))
(defun %tam-max (arr i a b) (declare (type (simple-array fixnum (*)) arr) (fixnum i a b))
  (setf (aref arr i) (max a (+ a b))) (aref arr i))
(defun %tam-max2 (arr i a b) (declare (type (simple-array fixnum (*)) arr) (fixnum i a b))
  (setf (aref arr i) (max (+ a b) (- a b))) (aref arr i))
(defun %tam-min (arr i a b) (declare (type (simple-array fixnum (*)) arr) (fixnum i a b))
  (setf (aref arr i) (min a (+ a b))) (aref arr i))
(defun %tam-min2 (arr i a b) (declare (type (simple-array fixnum (*)) arr) (fixnum i a b))
  (setf (aref arr i) (min (* a b) (- a b))) (aref arr i))
(defun %tam-if (arr i c a b) (declare (type (simple-array fixnum (*)) arr) (fixnum i a b))
  (setf (aref arr i) (if c (1+ a) (max a b))) (aref arr i))
(defun %tam-if2 (arr i c a b) (declare (type (simple-array fixnum (*)) arr) (fixnum i a b))
  (setf (aref arr i) (if c (+ a b) (if (> a b) (- a b) (* a b)))) (aref arr i))
(defun %tam-err (thunk)
  (handler-case (funcall thunk)
    (type-error (e) (list :type-error (typep (type-error-datum e) 'integer)))
    (error (e) (type-of e))))
(defvar *tam-arr* (make-array 4 :element-type 'fixnum :initial-element 0))

(deftest typed-array-store-minmax-if.values-and-errors
  (let* ((arr *tam-arr*) (mp most-positive-fixnum) (mn most-negative-fixnum))
    (list
     (%tam-knap (make-array 4 :element-type 'fixnum :initial-contents '(3 4 5 6))
                (make-array 4 :element-type 'fixnum :initial-contents '(4 5 6 7)) 10)
     (%tam-max arr 0 3 4) (%tam-max arr 1 -3 -4) (%tam-max2 arr 2 10 3) (%tam-min arr 3 3 4) (%tam-min2 arr 0 10 3)
     (%tam-err (lambda () (%tam-max arr 0 mp 1)))
     (= mn (%tam-err (lambda () (%tam-max arr 0 mn -1))))
     (= mp (%tam-err (lambda () (%tam-min arr 0 mp 1))))
     (%tam-err (lambda () (%tam-min arr 0 mn -1)))
     (%tam-err (lambda () (%tam-max2 arr 0 mp -1)))
     (= mp (+ 2 (%tam-err (lambda () (%tam-min2 arr 0 mp 2)))))
     (%tam-if arr 0 t 5 9) (%tam-if arr 1 nil 5 9) (%tam-if arr 2 nil 9 5)
     (%tam-if2 arr 0 t 5 9) (%tam-if2 arr 1 nil 9 5) (%tam-if2 arr 2 nil 5 9)
     (%tam-err (lambda () (%tam-if arr 0 t mp 0)))
     (%tam-err (lambda () (%tam-if2 arr 0 t mp 1)))
     (%tam-err (lambda () (%tam-if2 arr 0 nil mp mn)))))
  (12 7 -3 13 3 7 (:type-error t) t t (:type-error t) (:type-error t) t 6 9 9 14 4 45
   (:type-error t) (:type-error t) (:type-error t)))
