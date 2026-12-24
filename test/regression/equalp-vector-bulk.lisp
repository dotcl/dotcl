;;; EQUALP of two specialized vectors compares their storage (spans, floats element by element, a fixnum array against a double array
;;; without a box): a DoubleFloat pair was boxed per element (48 B). Same answers as the element-by-element definition.

(defun %eb-bytes (thunk)
  (funcall thunk)
  (min-allocated-bytes-logged thunk 3))

(defun %eb-vec (type n &optional (f #'identity))
  (let ((v (make-array n :element-type type))) (dotimes (i n v) (setf (aref v i) (funcall f i)))))

(defvar *%eb-d1* (%eb-vec 'double-float 10000 (lambda (i) (* i 0.5d0))))
(defvar *%eb-d2* (%eb-vec 'double-float 10000 (lambda (i) (* i 0.5d0))))
(defvar *%eb-f1* (%eb-vec 'fixnum 10000 (lambda (i) (* i 3))))
(defvar *%eb-d3* (%eb-vec 'double-float 10000 (lambda (i) (* i 3d0))))

(deftest-compiled-only equalp-bulk.no-allocation
  (list (< (%eb-bytes (lambda () (dotimes (k 10) (equalp *%eb-d1* *%eb-d2*)))) 20000)
        (< (%eb-bytes (lambda () (dotimes (k 10) (equalp *%eb-f1* *%eb-d3*)))) 20000))
  (t t))

(deftest equalp-bulk.values
  (list (equalp *%eb-d1* *%eb-d2*) (equalp *%eb-f1* *%eb-d3*) (equalp *%eb-d3* *%eb-f1*)
        (equalp *%eb-d1* *%eb-d3*)
        (equalp (%eb-vec 'fixnum 5) (%eb-vec 'fixnum 6)) (equalp (%eb-vec 'fixnum 0) (%eb-vec 'fixnum 0))
        (equalp (%eb-vec 'fixnum 0) (%eb-vec 'double-float 0))
        (equalp (%eb-vec 'fixnum 1 (lambda (i) (declare (ignore i)) 1)) (%eb-vec 'double-float 1 (lambda (i) (declare (ignore i)) 1d0)))
        (equalp (%eb-vec 'double-float 1 (lambda (i) (declare (ignore i)) -0d0)) (%eb-vec 'double-float 1 (lambda (i) (declare (ignore i)) 0d0)))
        (equalp (%eb-vec '(unsigned-byte 8) 4 (lambda (i) (* i 10))) (%eb-vec '(unsigned-byte 8) 4 (lambda (i) (* i 10))))
        (equalp (%eb-vec '(unsigned-byte 8) 4 #'1+) (%eb-vec '(unsigned-byte 16) 4 #'1+))
        (equalp (%eb-vec '(unsigned-byte 32) 3 #'1+) (%eb-vec '(unsigned-byte 32) 3 #'1+))
        (equalp (%eb-vec '(signed-byte 8) 3 #'-) (%eb-vec '(signed-byte 8) 3 #'-))
        (equalp (%eb-vec 'single-float 3 (lambda (i) (float i 1.0))) (%eb-vec 'single-float 3 (lambda (i) (float i 1.0)))))
  (t t t nil nil t t t t t t t t t))

(deftest equalp-bulk.nan-and-chars
  (let ((nan (- (* 1d300 1d300) (* 1d300 1d300))))
    (list (equalp (%eb-vec 'double-float 2 (lambda (i) (declare (ignore i)) nan)) (%eb-vec 'double-float 2 (lambda (i) (declare (ignore i)) nan)))
          (equalp (%eb-vec 'double-float 2 (lambda (i) (declare (ignore i)) nan)) (%eb-vec 'double-float 2 (lambda (i) (declare (ignore i)) 1d0)))
          (equalp (coerce "Hello" 'simple-string) "hELLO")
          (equalp "abc" "abd")
          (equalp (%eb-vec 'character 3 (lambda (i) (code-char (+ 65 i)))) (%eb-vec 'character 3 (lambda (i) (code-char (+ 97 i)))))
          (equalp (%eb-vec 'character 3 (lambda (i) (code-char (+ 65 i)))) (%eb-vec 'character 3 (lambda (i) (code-char (+ 66 i)))))
          (equalp "ABC" (%eb-vec 'character 3 (lambda (i) (code-char (+ 97 i)))))
          (equalp "" ""))) 
  (t nil t nil t nil t t))

(deftest equalp-bulk.general-and-shapes
  (let ((a (make-array 5 :adjustable t :fill-pointer 3 :initial-contents '(1 2 3 4 5)))
        (b (make-array 3 :initial-contents '(1 2 3)))
        (c (make-array 4 :adjustable t :fill-pointer 3 :element-type 'fixnum :initial-contents '(1 2 3 9)))
        (d (make-array 3 :element-type 'double-float :initial-contents '(1d0 2d0 3d0))))
    (list (equalp a b) (equalp a c) (equalp c d) (equalp a d)
          (equalp #(1 2 (3 4) "Ab") #(1 2.0 (3 4) "aB"))
          (equalp #(1 2 3) #(1 2 4))
          (equalp (make-array '(2 2) :initial-contents '((1 2) (3 4))) (make-array '(2 2) :initial-contents '((1 2) (3 4))))
          (equalp (make-array '(2 2) :initial-contents '((1 2) (3 4))) (make-array '(2 2) :initial-contents '((1 2) (3 5))))
          (equalp (make-array '(2 2) :element-type 'double-float :initial-element 1d0) (make-array '(2 2) :element-type 'fixnum :initial-element 1))
          (equalp (make-array '(1 4) :initial-element 0) (make-array '(2 2) :initial-element 0))
          (let ((x (list 1 2)) (y (list 1 2))) (setf (cdr (cdr x)) x (cdr (cdr y)) y) (equalp (vector x) (vector x)))
          (equalp (vector (vector 1 2.0d0) "x") (vector (vector 1.0d0 2) "X"))))
  (t t t t t nil t nil t nil t t))
