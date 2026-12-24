;;; (LOCALLY (DECLARE (TYPE (SIMPLE-ARRAY DOUBLE-FLOAT (* *)) V)) ...) on a variable bound outside: the elements of V are read as raw doubles,
;;; like those of an array declared where it is bound (opticl DISCRETE-CONVOLVE declares its kernel this way: a DoubleFloat per
;;; element read, 26 a pixel). AREF of a rank-2 double-float array local is a raw read. Same values, same errors.

(deftype %la-kernel () '(simple-array double-float (* *)))

(defun %la-bytes (thunk)
  (funcall thunk)
  (min-allocated-bytes-logged thunk 3))

(defun %la-sum (n v)
  (declare (type fixnum n))
  (let ((s 0d0))
    (declare (type double-float s))
    (locally (declare (type %la-kernel v))
      (dotimes (i n)
        (let ((x (aref v (mod i 5) (mod i 3))))
          (declare (type double-float x))
          (incf s x))))
    s))

(defvar *%la-k* (let ((a (make-array '(5 3) :element-type 'double-float)))
                  (dotimes (i 5) (dotimes (j 3) (setf (aref a i j) (+ (* i 10d0) j 0.5d0))))
                  a))

(deftest-compiled-only locally-array-declaration.no-allocation
  (< (%la-bytes (lambda () (%la-sum 100000 *%la-k*))) 100000)
  t)

(deftest locally-array-declaration.values
  (list (%la-sum 15 *%la-k*) (%la-sum 0 *%la-k*) (%la-sum 1 *%la-k*)
        (%la-sum 3 (make-array '(5 3) :element-type 'double-float :initial-element 2.5d0)))
  (#.(let ((s 0d0)) (dotimes (i 15) (incf s (+ (* (mod i 5) 10d0) (mod i 3) 0.5d0))) s) 0.0d0 0.5d0 7.5d0))

(defun %la-read (v i j)
  (declare (type fixnum i j))
  (aref (the (simple-array double-float (* *)) v) i j))

(defun %la-corner (v)
  (let ((r 0d0))
    (declare (type double-float r))
    (locally (declare (type %la-kernel v))
      (incf r (aref v 0 0))
      (incf r (aref v 4 2)))
    r))

(deftest locally-array-declaration.edges
  (list (%la-corner *%la-k*) (%la-read *%la-k* 4 2) (%la-read *%la-k* 0 0))
  (43.0d0 42.5d0 0.5d0))

(deftest-compiled-only locally-array-declaration.out-of-range
  (list (handler-case (%la-sum 100 (make-array '(2 2) :element-type 'double-float :initial-element 1d0)) (error () :error))
        (handler-case (%la-sum 1 (make-array '(0 0) :element-type 'double-float)) (error () :error))
        (handler-case (%la-corner (make-array '(1 1) :element-type 'double-float)) (error () :error)))
  (:error :error :error))

;; a variable the body assigns or closes over is left as it was: the assignment is seen after the LOCALLY
(defun %la-assigned (v w)
  (locally (declare (type %la-kernel v))
    (setq v w)
    (aref v 0 0)))

(defun %la-mv (v)
  (locally (declare (type %la-kernel v))
    (values (aref v 0 0) (aref v 1 1) (array-dimension v 0))))

(deftest locally-array-declaration.assigned-and-values
  (list (%la-assigned (make-array '(1 1) :element-type 'double-float :initial-element 1d0)
                      (make-array '(1 1) :element-type 'double-float :initial-element 9d0))
        (multiple-value-list (%la-mv *%la-k*)))
  (9.0d0 (0.5d0 11.5d0 5)))
