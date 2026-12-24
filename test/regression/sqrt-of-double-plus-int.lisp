;;; (SQRT (+ 1d0 I)) with I a counter that is not negative: the sum is a double that is not negative, so the root is a double
;;; and a loop that accumulates it is raw (a LET of 0d0 updated by INCF, 4 boxes an iteration before). A sum or product with
;;; an integer that may be negative keeps the general path, whose root of a negative double is a complex.

(setf dotcl:*save-sil* t)

(defun %spi-alloc () (dotnet:static "System.GC" "GetAllocatedBytesForCurrentThread"))

(defun %spi-loop (n)
  (let ((s 0d0))
    (dotimes (i n) (incf s (/ (sqrt (+ 1d0 i)) (exp (* 1d-6 i)))))
    s))

(defun %spi-product (n) (let ((s 0d0)) (dotimes (i n) (incf s (sqrt (* 2.5d0 i)))) s))
(defun %spi-neg (k) (declare (fixnum k)) (sqrt (+ 1d0 k)))
(defun %spi-neg2 (k) (declare (type (integer -10 10) k)) (sqrt (- 0d0 k)))
(defun %spi-big (k) (declare (type (integer 0 1000000000000) k)) (sqrt (+ 0.5d0 k)))
(defun %spi-neg-double (x) (declare (double-float x)) (sqrt (+ x 1)))
(defun %spi-sil-has (fn text) (and (search text (%flat-text (dotcl:function-sil fn))) t))

(deftest sqrt-of-double-plus-int.values
  (list (format nil "~,6F" (%spi-loop 1000)) (%spi-loop 0) (%spi-loop 1)
        (format nil "~,6F" (%spi-product 100))
        (%spi-neg 3) (%spi-neg -5) (%spi-neg -1) (%spi-neg2 4) (%spi-neg2 -9)
        (%spi-big 0) (%spi-big 8) (%spi-big 1000000000000)
        (%spi-neg-double 3d0) (%spi-neg-double -4d0))
  ("21084.816571" 0d0 1d0 "1045.864750"
   2d0 #C(0d0 2d0) 0d0 #C(0d0 2d0) 3d0
   0.7071067811865476d0 2.9154759474226504d0 1000000.00000025d0
   2d0 #C(0d0 1.7320508075688772d0)))

(deftest-compiled-only sqrt-of-double-plus-int.path
  (list (%spi-sil-has #'%spi-loop "SqrtDoubleBoxed")
        (%spi-sil-has #'%spi-loop "Math.SqrtDouble")
        (%spi-sil-has #'%spi-product "SqrtDoubleBoxed")
        (%spi-sil-has #'%spi-neg "SqrtDoubleBoxed")
        (%spi-sil-has #'%spi-neg2 "SqrtDoubleBoxed"))
  (nil t nil t t))

(deftest-compiled-only sqrt-of-double-plus-int.allocation
  (progn (%spi-loop 1000)
         (< (min-allocated-bytes-logged (lambda () (%spi-loop 100000))) 20000))
  t)

(setf dotcl:*save-sil* nil)
