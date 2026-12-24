;;; (incf s X) / (setq s (+ s X)) / (decf s X) of a FIXNUM variable S and an untyped X (an element of a
;;; general vector, a list element, a hash value, an untyped slot) is added on raw int64s when X is a
;;; fixnum: no Fixnum is allocated for S or the sum. A result or an operand that is not a fixnum behaves as
;;; before: the generic add, then the declaration's type error.

(defun %fau-incf (v j) (let ((s 0)) (declare (fixnum s)) (incf s (svref v j)) s))
(defun %fau-plus (v j s) (declare (fixnum s)) (setq s (+ s (aref v j))) s)
(defun %fau-decf (v j s) (declare (fixnum s)) (decf s (aref v j)) s)
(defun %fau-undeclared (v j s) (incf s (svref v j)) s)
(defun %fau-error-p (thunk) (handler-case (progn (funcall thunk) nil) (type-error () t)))

(deftest fixnum-accumulate-untyped-element.values
  (let ((v (vector 5 -7 most-positive-fixnum most-negative-fixnum 0)))
    (list (%fau-incf v 0) (%fau-incf v 1) (%fau-plus v 0 10) (%fau-plus v 1 10)
          (%fau-plus v 2 0) (%fau-plus v 3 -0) (%fau-plus v 2 -1) (%fau-plus v 3 1)
          (%fau-decf v 0 10) (%fau-decf v 4 3)))
  (5 -7 15 3 9223372036854775807 -9223372036854775808 9223372036854775806 -9223372036854775807 5 3))

(deftest-emitting-only fixnum-accumulate-untyped-element.overflow-is-the-declaration-error
  (let ((v (vector most-positive-fixnum most-negative-fixnum)))
    (list (%fau-error-p (lambda () (%fau-plus v 0 1)))
          (%fau-error-p (lambda () (%fau-plus v 1 -1)))
          (%fau-error-p (lambda () (%fau-decf v 0 -2)))
          (%fau-error-p (lambda () (%fau-decf v 1 1)))))
  (t t t t))

(deftest-emitting-only fixnum-accumulate-untyped-element.non-fixnum-element
  (let ((v (vector (expt 2 70) 1.5 nil "x" 1/2)))
    (list (%fau-error-p (lambda () (%fau-incf v 0)))
          (%fau-error-p (lambda () (%fau-incf v 1)))
          (%fau-error-p (lambda () (%fau-incf v 2)))
          (%fau-error-p (lambda () (%fau-incf v 3)))
          (%fau-error-p (lambda () (%fau-incf v 4)))))
  (t t t t t))

(deftest fixnum-accumulate-untyped-element.bignum-result-without-declaration
  (let ((v (vector most-positive-fixnum 1.5 (expt 2 70))))
    (list (%fau-undeclared v 0 1) (%fau-undeclared v 1 1) (%fau-undeclared v 2 1)))
  (9223372036854775808 2.5 1180591620717411303425))

(defun %fau-loop (v)
  (let ((s 0)) (declare (fixnum s))
    (dotimes (i 3000) (incf s (svref v (mod i 100))))
    s))
(defun %fau-hash (h) (let ((s 0)) (declare (fixnum s)) (dotimes (i 100) (incf s (gethash i h 0))) s))
(defun %fau-list (l) (let ((s 0)) (declare (fixnum s)) (dolist (x l) (incf s x)) s))

(deftest fixnum-accumulate-untyped-element.loops
  (let ((v (make-array 100)) (h (make-hash-table)))
    (dotimes (i 100) (setf (svref v i) (* i 3) (gethash i h) i))
    (list (%fau-loop v) (%fau-hash h) (%fau-list (list 1 2 3 4))))
  (445500 4950 10))

(defun %fau-big-loop (v)
  (let ((s 0)) (declare (fixnum s))
    (dotimes (i 3000) (incf s (svref v (mod i 100))))
    s))

(deftest-compiled-only fixnum-accumulate-untyped-element.no-boxing
  (let ((v (make-array 100 :initial-element 1000003)))
    (%fau-big-loop v)
    ;; 3000 steps, about 48 bytes a step before; none now
    (< (min-allocated-bytes (lambda () (%fau-big-loop v))) 20000))
  t)
