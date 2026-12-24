;;; (row-major-aref A I) on a local declared a double-float array of rank 2 or more, read where a
;;; double is wanted, is a raw double read (Runtime.RowMajorArefD): no DoubleFloat is built per element.
;;; Values, the error for an index out of range and the other element types are as before.

(setf dotcl:*save-sil* t)

(defun %rmd-count (needle fn)
  (let ((s (format nil "~S" (dotcl:function-sil fn))) (k 0) (p 0))
    (loop (let ((q (search needle s :start2 p)))
            (if q (progn (incf k) (setq p (+ q 1))) (return k))))))

(defun %rmd-sum2 (a n)
  (declare (type (simple-array double-float (4 5)) a) (fixnum n))
  (let ((s 0d0))
    (declare (double-float s))
    (dotimes (i n) (incf s (row-major-aref a i)))
    s))

(defun %rmd-sum3 (a n)
  (declare (type (simple-array double-float (2 3 4)) a) (fixnum n))
  (let ((s 0d0))
    (declare (double-float s))
    (dotimes (i n) (incf s (* 2d0 (row-major-aref a i))))
    s))

(defun %rmd-sum-single (a n)
  (declare (type (simple-array single-float (4 5)) a) (fixnum n))
  (let ((s 0f0))
    (declare (single-float s))
    (dotimes (i n) (incf s (row-major-aref a i)))
    s))

(defun %rmd-sum-fixnum (a n)
  (declare (type (simple-array fixnum (4 5)) a) (fixnum n))
  (let ((s 0))
    (declare (fixnum s))
    (dotimes (i n) (incf s (row-major-aref a i)))
    s))

(defun %rmd-sum1 (a n)
  (declare (type (simple-array double-float (20)) a) (fixnum n))
  (let ((s 0d0))
    (declare (double-float s))
    (dotimes (i n) (incf s (row-major-aref a i)))
    s))

(defun %rmd-fill (a)
  (dotimes (i (array-total-size a) a) (setf (row-major-aref a i) (coerce (1+ i) (array-element-type a)))))

(deftest row-major-aref-double.values
  (list (%rmd-sum2 (%rmd-fill (make-array '(4 5) :element-type 'double-float)) 20)
        (%rmd-sum2 (%rmd-fill (make-array '(4 5) :element-type 'double-float)) 7)
        (%rmd-sum3 (%rmd-fill (make-array '(2 3 4) :element-type 'double-float)) 24)
        (%rmd-sum-single (%rmd-fill (make-array '(4 5) :element-type 'single-float)) 20)
        (%rmd-sum-fixnum (%rmd-fill (make-array '(4 5) :element-type 'fixnum)) 20)
        (%rmd-sum1 (%rmd-fill (make-array 20 :element-type 'double-float)) 20))
  (210d0 28d0 600d0 210f0 210 210d0))

(deftest row-major-aref-double.out-of-range-is-the-same-error
  (let ((a (%rmd-fill (make-array '(4 5) :element-type 'double-float))))
    (list (handler-case (%rmd-sum2 a 21) (error (c) (type-of c)))
          (handler-case (row-major-aref a 20) (error (c) (type-of c)))
          (handler-case (row-major-aref a -1) (error (c) (type-of c)))))
  (type-error type-error type-error))

(deftest-emitting-only row-major-aref-double.raw-read
  (list (%rmd-count "RowMajorArefD" #'%rmd-sum2)
        (%rmd-count "RowMajorArefL" #'%rmd-sum2)
        (%rmd-count "RowMajorArefD" #'%rmd-sum3)
        (%rmd-count "RowMajorArefD" #'%rmd-sum-single)
        (%rmd-count "RowMajorArefD" #'%rmd-sum-fixnum))
  (1 0 1 0 0))

(defun %rmd-alloc (thunk)
  (funcall thunk)
  (min-allocated-bytes-logged thunk 3))

(deftest-compiled-only row-major-aref-double.no-box-per-element
  (let ((a (%rmd-fill (make-array '(4 5) :element-type 'double-float))))
    (< (%rmd-alloc (lambda () (dotimes (i 2000) (%rmd-sum2 a 20)))) 100000))
  t)
