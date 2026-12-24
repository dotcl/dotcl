;;; (the fixnum (+ a b c)) with SAFETY 0 and three or more fixnum operands is computed by wrapping adds, as the
;;; two-operand form is: the THE asserts the whole sum fits, so the partial sums may leave the range and the answer
;;; is still exact. Below SAFETY 0 the forms are as before. fset's WB-Set-Tree-Node size is this shape.

(setf dotcl:*save-sil* t)

(declaim (ftype (function (t) fixnum) %tn-one))
(defun %tn-one (x) (if (integerp x) x 1))
(declaim (notinline %tn-one))

(defun %tn-sum3 (a b c) (declare (optimize (speed 3) (safety 0))) (the fixnum (+ (%tn-one a) (%tn-one b) (%tn-one c))))
(defun %tn-sum4 (a b c d) (declare (optimize (speed 3) (safety 0))) (the fixnum (+ (%tn-one a) (%tn-one b) (%tn-one c) (%tn-one d))))
(defun %tn-sub3 (a b c) (declare (optimize (speed 3) (safety 0))) (the fixnum (- (%tn-one a) (%tn-one b) (%tn-one c))))
(defun %tn-mul3 (a b c) (declare (optimize (speed 3) (safety 0))) (the fixnum (* (%tn-one a) (%tn-one b) (%tn-one c))))
(defun %tn-sum3-typed (a b c) (declare (type fixnum a b c) (optimize (speed 3) (safety 0))) (the fixnum (+ a b c)))
;; Close by: below safety 0 the sum is checked as it was, and an untyped operand or a sum without THE stays generic.
(defun %tn-sum3-safe (a b c) (declare (optimize (speed 1) (safety 1))) (the fixnum (+ (%tn-one a) (%tn-one b) (%tn-one c))))
(defun %tn-sum3-bare (a b c) (declare (optimize (speed 3) (safety 0))) (+ (%tn-one a) (%tn-one b) (%tn-one c)))
(defun %tn-sil (fn) (%flat-text (dotcl:function-sil fn)))

(deftest %tn-values
  (let ((big 9223372036854775807) (small -9223372036854775808))
    (list (%tn-sum3 1 2 3) (%tn-sum3 0 0 0) (%tn-sum3 -1 -2 -3)
          ;; partial sums leave int64, the total fits
          (%tn-sum3 big 1 -5) (%tn-sum3 small -1 5)
          (%tn-sum4 big 1 1 -7) (%tn-sum4 1 2 3 4)
          (%tn-sub3 small 1 -9) (%tn-sub3 10 3 2)
          (%tn-mul3 3 5 7) (%tn-mul3 4294967296 4294967296 0) (%tn-mul3 -3 5 7)
          (%tn-sum3-typed big 1 -5) (%tn-sum3-typed 7 8 9)
          (%tn-sum3-safe 1 2 3) (%tn-sum3-bare 1 2 3)
          ;; the bare sum stays an integer of any size
          (%tn-sum3-bare big big big)))
  (6 0 -6
   9223372036854775803 -9223372036854775804
   9223372036854775802 10
   -9223372036854775800 5
   105 0 -105
   9223372036854775803 24
   6 6
   27670116110564327421))

(deftest-emitting-only %tn-no-generic-add
  (flet ((generic (fn) (and (or (search "Runtime.AddOrMin" (%tn-sil fn)) (search "Runtime.Add\"" (%tn-sil fn))) t)))
    (list (generic #'%tn-sum3) (generic #'%tn-sum4) (generic #'%tn-sub3) (generic #'%tn-mul3)
          (generic #'%tn-sum3-typed) (generic #'%tn-sum3-bare)))
  (nil nil nil nil nil t))
(setf dotcl:*save-sil* nil)
