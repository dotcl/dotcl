;;; A FUNCALL with a known fixnum argument calls a function that has a typed entry of that shape through the typed
;;; entry, and any other callable (a closure, a function with no declarations, a symbol, a function whose entry is
;;; of another shape) as an ordinary call. Values, errors and APPLY are the same either way.

(defun %fte-typed (v i) (declare (type fixnum i)) (if (listp v) (+ i (length v)) (+ i 1)))
(defun %fte-plain (v i) (list (length v) i))
(defun %fte-range (x y) (declare (type (integer 0 100) x)) (+ x y))
(defun %fte-values (v i) (declare (type fixnum i)) (values (+ i (length v)) :second))
(defun %fte-dbl (x i) (declare (type double-float x) (type fixnum i)) (+ x i))

(defun %fte-run (f n)
  (declare (type fixnum n))
  (let ((acc '()))
    (dotimes (i n) (push (funcall f '(1 2) i) acc))
    (nreverse acc)))

(defun %fte-run-d (f n)
  (declare (type fixnum n))
  (let ((acc '()) (x 0.5d0))
    (declare (type double-float x))
    (dotimes (i n) (push (funcall f x i) acc))
    (nreverse acc)))

(defun %fte-big (f)
  (let ((k 200)) (declare (type fixnum k)) (funcall f k 1)))

(deftest funcall-typed-entry-fallback.callables
  (list (%fte-run #'%fte-typed 3)
        (%fte-run '%fte-typed 3)
        (%fte-run #'%fte-plain 2)
        (%fte-run (lambda (v i) (list (length v) (* i 10))) 3)
        (let ((k 5)) (%fte-run (lambda (v i) (+ k i (length v))) 3))
        (%fte-run #'list 1)
        (%fte-run #'%fte-values 3))
  ((2 3 4) (2 3 4) ((2 0) (2 1)) ((2 0) (2 10) (2 20)) (7 8 9) (((1 2) 0)) (2 3 4)))

(deftest funcall-typed-entry-fallback.double-argument
  (list (%fte-run-d #'%fte-dbl 3)
        (%fte-run-d (lambda (x i) (* x (1+ i))) 3)
        (%fte-run-d #'+ 2))
  ((0.5d0 1.5d0 2.5d0) (0.5d0 1.0d0 1.5d0) (0.5d0 1.5d0)))

(deftest funcall-typed-entry-fallback.declared-range
  (list (%fte-big (lambda (x y) (+ x y)))
        (handler-case (%fte-big #'%fte-range) (type-error () :type-error))
        (let ((k 7)) (declare (type fixnum k)) (funcall #'%fte-range k 1)))
  (201 :type-error 8))

(deftest funcall-typed-entry-fallback.apply
  (list (apply #'%fte-typed '(1 2) '(5))
        (apply '%fte-plain '(1 2 3) '(5))
        (apply (lambda (v i) (+ (length v) i)) '(1 2) '(5))
        (let ((f #'%fte-typed)) (funcall f '(1 2 3) 4)))
  (7 (3 5) 7 7))

(deftest funcall-typed-entry-fallback.values-and-redefinition
  (let ((r '()))
    (flet ((one (f i) (declare (type fixnum i)) (list (funcall f '(1) i) :after)))
      (push (one #'%fte-values 4) r)
      (push (one (lambda (v i) (values (+ i (length v)) 'ignored)) 4) r)
      (push (multiple-value-list (funcall #'%fte-values '(1 2) 3)) r)
      (push (progn (defun %fte-redef (v i) (declare (type fixnum i)) (+ i (length v)))
                   (one #'%fte-redef 1)) r)
      (push (progn (defun %fte-redef (v i) (list v i))
                   (one #'%fte-redef 1)) r))
    (nreverse r))
  ((5 :after) (5 :after) (5 :second) (2 :after) (((1) 1) :after)))
