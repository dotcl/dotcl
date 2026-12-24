;;; (LET ((X (MAKE-ARRAY N :ELEMENT-TYPE 'DOUBLE-FLOAT))) ...) with N a variable of no declared type: when N is a fixnum, the
;;; arrays are rank-1 simple arrays of a known element type and their elements are read and written raw. N could also
;;; hold a list of dimensions, which the second copy of the LET still handles, so every answer is the same as before.

(defun %mad-alloc () (dotnet:static "System.GC" "GetAllocatedBytesForCurrentThread"))

(defun %mad-run (n steps)
  (let ((x (make-array n :element-type 'double-float)) (v (make-array n :element-type 'double-float)))
    (dotimes (i n) (setf (aref x i) (/ i 100d0) (aref v i) 0d0))
    (dotimes (s steps)
      (dotimes (i n)
        (let* ((f (- (sin (aref x i)))) (nv (+ (aref v i) (* 0.01d0 f))))
          (setf (aref v i) nv (aref x i) (+ (aref x i) (* 0.01d0 nv))))))
    (let ((e 0d0)) (dotimes (i n) (incf e (* 0.5d0 (expt (aref v i) 2)))) (format nil "~,6F" e))))

(defun %mad-dims (d)
  (let ((a (make-array d :element-type 'double-float :initial-element 1.5d0)))
    (let ((e (if (plusp (array-total-size a)) (row-major-aref a 0) :none)))
      (list (array-rank a) (array-dimensions a) (array-total-size a) e (type-of e)))))

(defun %mad-two (n m)
  (let ((a (make-array n :element-type 'double-float)) (b (make-array m :element-type '(unsigned-byte 8) :initial-element 7)) (c (make-array n)))
    (list (length a) (length b) (length c) (aref b (1- (length b))) (aref a 0))))

(defun %mad-mutated (n)
  (let ((a (make-array n :element-type 'double-float)))
    (setq n 3)
    (list (length a) n)))

(defvar *mad-special* 4)
(defun %mad-special () (let ((a (make-array *mad-special* :element-type 'double-float))) (length a)))

(defun %mad-chars (n) (let ((s (make-array n :element-type 'character :initial-element #\z))) (list (length s) (type-of s))))

(deftest make-array-dim-guard.values
  (list (%mad-run 50 20)
        (%mad-dims 3) (%mad-dims '(2 3)) (%mad-dims 0) (%mad-dims '(0 4))
        (%mad-two 4 5) (%mad-two 1 1)
        (%mad-mutated 6) (%mad-special) (%mad-chars 3) (%mad-chars 0))
  ("0.076034" (1 (3) 3 1.5d0 double-float) (2 (2 3) 6 1.5d0 double-float) (1 (0) 0 :none keyword) (2 (0 4) 0 :none keyword)
   (4 5 4 7 0d0) (1 1 1 7 0d0)
   (6 3) 4 (3 (simple-array character (3))) (0 (simple-array character (0)))))

(deftest make-array-dim-guard.errors
  (list (handler-case (%mad-dims -1) (error () :error))
        (handler-case (%mad-dims 'x) (error () :error))
        (handler-case (%mad-dims 1.5) (error () :error)))
  (:error :error :error))

(deftest-compiled-only make-array-dim-guard.allocation
  (progn (%mad-run 500 5)
         (< (min-allocated-bytes-logged (lambda () (%mad-run 500 20))) 100000))
  t)
