;;; AREF with an arithmetic subscript compiles the subscript as a raw int64 when
;;; its operands are fixnums, and the fallback still handles a non-fixnum value.

(defun %aai-read (a y x)
  (aref a (+ (* y 1000) x)))

(defun %aai-write (a y x v)
  (setf (aref a (+ (* y 1000) x)) v)
  v)

(defun %aai-index-sum (y x)
  (+ (* y 1000) x))

(deftest aref-arithmetic-index.values
  (let ((a (make-array 1000000 :initial-element 0)))
    (%aai-write a 700 5 42)
    (%aai-write a 999 999 77)
    (%aai-write a 701 7 (%aai-index-sum 701 7))
    (list (%aai-read a 700 5)
          (%aai-read a 999 999)
          (%aai-read a 701 7)
          (%aai-write a 700 5 12)
          (%aai-read a 700 5)
          (handler-case (%aai-read a 'x 0) (type-error () :type-error))
          (handler-case (%aai-read a (+ (/ 1 3) (identity 1/3)) 0) (type-error () :type-error))))
  (42 77 701007 12 12 :type-error :type-error))

(defparameter *aai-a* (make-array 1000000 :initial-element 0))
(defparameter *aai-b* (make-array 1000000 :initial-element 0))

(defun %aai-run (a b)
  (let ((acc 0))
    (dotimes (i 1000)
      (let ((y (+ 700 (mod i 300)))
            (x (mod (* i 7) 1000)))
        (setf (aref b (+ (* y 1000) x)) i)
        (setq acc (+ acc (aref a (+ (* y 1000) x))))))
    acc))

(deftest-compiled-only aref-arithmetic-index.no-index-box
  (list (< (min-allocated-bytes (lambda () (%aai-run *aai-a* *aai-b*))) 1000))
  (t))

;;; Index arithmetic of many shapes: values and refusals as SBCL answers them.
(defun %aai-r1 (a y x) (aref a (+ (* y 1000) x)))
(defun %aai-r2 (a i) (aref a (- i 1)))
(defun %aai-r3 (a i) (aref a (mod i 10)))
(defun %aai-r4 (a i) (aref a (rem i 10)))
(defun %aai-r5 (a i) (aref a (* i 1/2)))
(defun %aai-r6 (a i) (aref a (1+ i)))
(defun %aai-r7 (a i) (aref a (1- i)))
(defun %aai-r8 (a i) (aref a (+ i 0.0)))
(defun %aai-r9 (a i) (aref a (* i 2)))
(defun %aai-w1 (a i v) (setf (aref a (+ i 1)) v))
(defun %aai-w2 (a i v) (setf (aref a (* i 1/2)) v))
(defun %aai-d1 (a i j) (aref a (+ i 1) (* j 1)))
(defun %aai-try (f) (handler-case (funcall f) (error () :error)))

(deftest aref-arithmetic-index.shapes
(let* ((*print-pretty* nil) (a (make-array 20 :initial-contents (loop for i below 20 collect (* i 10)))) (b (make-array '(5 5) :initial-contents (loop for i below 5 collect (loop for j below 5 collect (+ (* i 10) j)))))
       (big (expt 2 70)))
  (prin1-to-string
    (list (%aai-try (lambda () (%aai-r1 (make-array 5000 :initial-element 0) 3 4)))
          (%aai-try (lambda () (%aai-r2 a 5))) (%aai-try (lambda () (%aai-r2 a 0))) (%aai-r3 a 25) (%aai-r3 a -3) (%aai-try (lambda () (%aai-r4 a -13))) (%aai-r4 a 25)
          (%aai-try (lambda () (%aai-r5 a 8))) (%aai-try (lambda () (%aai-r5 a 7))) (%aai-r6 a 3) (%aai-try (lambda () (%aai-r7 a 3))) (%aai-try (lambda () (%aai-r7 a 0)))
          (%aai-try (lambda () (%aai-r8 a 3))) (%aai-r9 a 4) (%aai-try (lambda () (%aai-r9 a 10)))
          (%aai-try (lambda () (%aai-r9 a big))) (%aai-try (lambda () (%aai-r6 a (1- (expt 2 63))))) (%aai-try (lambda () (%aai-r2 a (- (expt 2 63)))))
          (%aai-try (lambda () (%aai-r9 a (expt 2 62)))) (%aai-try (lambda () (%aai-r2 a 'x)))
          (%aai-w1 a 2 :v) (aref a 3) (%aai-try (lambda () (%aai-w1 a 19 :x))) (%aai-w2 a 6 :h) (aref a 3) (%aai-try (lambda () (%aai-w2 a 5 :bad)))
          (%aai-d1 b 1 2) (%aai-try (lambda () (%aai-d1 b 4 0))) (%aai-try (lambda () (%aai-d1 b 0 5)))
          (%aai-r3 (make-array 10 :element-type 'fixnum :initial-element 7) 13)
          (%aai-r6 "abcdef" 2) (%aai-r6 (vector 1 2 3) 1) (%aai-try (lambda () (%aai-r6 (vector 1 2 3) 2))))))
  "(0 40 :ERROR 50 70 :ERROR 50 40 :ERROR 40 20 :ERROR :ERROR 80 :ERROR :ERROR :ERROR :ERROR :ERROR :ERROR :V :V :ERROR :H :H :ERROR 22 :ERROR :ERROR 7 #\\d 3 :ERROR)")

;;; An intermediate that leaves int64 inside MOD / REM while the final index is in range
;;; still finds the element (the arithmetic falls back to bignums), as in SBCL.
(defun %aai-h1 (v a b) (aref v (mod (* a b) 10)))
(defun %aai-h2 (v a b) (aref v (rem (+ a b) 7)))
(defun %aai-h3 (v a b c) (aref v (mod (- (* a b) c) 11)))
(defun %aai-h4 (v a b) (declare (type fixnum a b)) (aref v (mod (* a b) 10)))
(defun %aai-h5 (v a b) (declare (type (signed-byte 64) a b)) (aref v (rem (+ a b) 7)))
(defun %aai-h6 (v a b c) (declare (type (signed-byte 64) a b c))
  (setf (aref v (mod (- (* a b) c) 11)) :w) (position :w v))
(defun %aai-h7 (v a b) (aref v (mod (+ (* a b) (* a b)) 10)))
(defun %aai-h8 (v a b) (aref v (rem (- (* a b)) 10)))
(defmacro %aai-tr (f) `(handler-case ,f (error () :error)))

(deftest aref-arithmetic-index.overflow-inside-mod
  (let ((v (make-array 16 :initial-contents (loop for i below 16 collect (* i 3)))))
    (list (%aai-tr (%aai-h1 v (expt 2 40) (expt 2 40))) (%aai-tr (%aai-h2 v (expt 2 62) (expt 2 62)))
          (%aai-tr (%aai-h3 v (expt 2 40) (expt 2 40) 5))
          (%aai-tr (%aai-h3 v (expt 2 40) (expt 2 40) (- (expt 2 62))))
          (%aai-tr (%aai-h1 v (expt 2 31) (expt 2 31))) (%aai-tr (%aai-h1 v (- (expt 2 40)) (expt 2 40)))
          (%aai-tr (%aai-h2 v (1- (expt 2 62)) (1- (expt 2 62))))
          (%aai-tr (%aai-h2 v (- (expt 2 62)) (- (expt 2 62))))
          (%aai-tr (%aai-h4 v (expt 2 40) (expt 2 40))) (%aai-tr (%aai-h5 v (expt 2 62) (expt 2 62)))
          (%aai-tr (%aai-h5 v (1- (expt 2 63)) (1- (expt 2 63))))
          (%aai-tr (%aai-h6 (copy-seq v) (expt 2 40) (expt 2 40) 5))
          (%aai-tr (%aai-h7 v (expt 2 40) (expt 2 40))) (%aai-tr (%aai-h8 v (expt 2 40) (expt 2 40)))
          (%aai-tr (%aai-h1 v (1- (expt 2 63)) (1- (expt 2 63))))))
  (18 3 21 15 12 12 18 :error 18 3 0 7 6 :error 27))
