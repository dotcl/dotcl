;;; A parallel LET that binds an array made with a literal element type and a variable after it is nested into
;;; LETs when no init mentions a variable the LET binds. The answers are those of SBCL.

(defun lanp-1 (w)
  (let ((v (make-array 3 :element-type 'fixnum :initial-element 1)) (s w))
    (declare (fixnum s)) (incf s (aref v 0)) (list s (length v))))
(defun lanp-2 ()
  (let ((a (make-array 2 :element-type 'double-float :initial-element 1d0))
        (b (make-array 2 :element-type 'double-float :initial-element 2d0)) (d 0d0))
    (dotimes (i 2) (incf d (* (aref a i) (aref b i)))) d))
(defun lanp-3 (x)
  (let ((x (make-array 2 :element-type 'fixnum :initial-element 5)) (y x)) (list (length x) y)))
(defun lanp-4 ()
  (let ((v (make-array 2 :element-type 'fixnum :initial-element 5)) (v2 (make-array 2 :element-type 'bit :initial-element 1)) (n 0))
    (incf n (+ (aref v 1) (aref v2 0))) n))

(deftest let-array-nesting-parallel.declared-accumulator (multiple-value-list (lanp-1 5)) ((6 3)))
(deftest let-array-nesting-parallel.two-arrays-and-dot-product (multiple-value-list (lanp-2)) (4.0d0))
(deftest let-array-nesting-parallel.init-reads-outer-binding-of-same-name (multiple-value-list (lanp-3 9)) ((2 9)))
(deftest let-array-nesting-parallel.fixnum-and-bit-arrays (multiple-value-list (lanp-4)) (6))
