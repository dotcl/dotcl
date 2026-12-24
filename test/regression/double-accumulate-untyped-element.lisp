;;; (incf d X) / (setq d (+ d X)) / (decf d X) / (* d X) of a DOUBLE-FLOAT variable D and an X of no known type (an
;;; element of a general vector, a list element, a hash value, a slot) is computed on a raw double when X is a
;;; double-float or a small fixnum: no DoubleFloat is allocated for D or the sum. Any other X takes the generic
;;; operation and the checked unbox, so its value, or the declaration's type error, is what it was.

(defun %dau-add (d x) (declare (double-float d)) (incf d (car (list x))) d)
(defun %dau-sub (d x) (declare (double-float d)) (decf d (svref (vector x) 0)) d)
(defun %dau-mul (d x) (declare (double-float d)) (setq d (* d (car (list x)))) d)
(defun %dau-plus (d x) (declare (double-float d)) (setq d (+ d (aref (vector x) 0))) d)
(defun %dau-err (fn d x)
  (handler-case (funcall fn d x)
    (type-error (c) (list :type-error (type-error-datum c) (type-error-expected-type c)))))

(defparameter *dau-inf* (* most-positive-double-float 1d0))
(defparameter *dau-xs*
  (list 0d0 -0d0 1.5d0 -2.25d0 1d300 5 -7 0 (expt 2 53) (- (expt 2 53)) (1+ (expt 2 53)) most-positive-fixnum
        most-negative-fixnum (expt 2 70) (- (expt 2 70)) 2.5f0 -0.0f0))

(deftest double-accumulate-untyped-element.same-as-generic
  (loop for d in (list 0d0 -0d0 1.5d0 -3d0 1d300)
        always (loop for x in *dau-xs*
                     always (and (eql (%dau-add d x) (+ d x))
                                 (eql (%dau-sub d x) (- d x))
                                 (eql (%dau-mul d x) (* d x))
                                 (eql (%dau-plus d x) (+ d x)))))
  t)

(deftest double-accumulate-untyped-element.signed-zero
  (list (%dau-add -0d0 -0d0) (%dau-add -0d0 0d0) (%dau-sub 0d0 0d0) (%dau-sub -0d0 0d0) (%dau-mul -1d0 0)
        (%dau-mul 0d0 -3))
  (-0.0d0 0.0d0 0.0d0 -0.0d0 -0.0d0 -0.0d0))

(deftest double-accumulate-untyped-element.non-number-is-the-declaration-error
  (list (%dau-err #'%dau-add 1d0 nil) (%dau-err #'%dau-sub 1d0 "x") (%dau-err #'%dau-mul 1d0 'a)
        (%dau-err #'%dau-plus 1d0 nil))
  ((:type-error nil number) (:type-error "x" number) (:type-error a number) (:type-error nil number)))

(deftest double-accumulate-untyped-element.ratio-and-bignum-operands
  (list (%dau-add 1d0 1/2) (%dau-mul 2d0 1/4) (%dau-add 0d0 (expt 2 70)) (%dau-sub 0d0 (expt 2 70)))
  (1.5d0 0.5d0 1.1805916207174113d21 -1.1805916207174113d21))

(defun %dau-loop (v)
  (let ((d 0d0)) (declare (double-float d))
    (dotimes (i 3000) (incf d (svref v (mod i 100))))
    d))
(defun %dau-hash (h) (let ((d 0d0)) (declare (double-float d)) (dotimes (i 100) (incf d (gethash i h 0))) d))
(defun %dau-list (l) (let ((d 0d0)) (declare (double-float d)) (dolist (x l) (incf d x)) d))

(deftest double-accumulate-untyped-element.loops
  (let ((v (make-array 100)) (h (make-hash-table)))
    (dotimes (i 100) (setf (svref v i) (if (evenp i) (* i 3) (* i 0.5d0)) (gethash i h) (if (evenp i) i 0.25d0)))
    (list (%dau-loop v) (%dau-hash h) (%dau-list (list 1 2.5d0 3))))
  (258000.0d0 2462.5d0 6.5d0))

(defun %dau-big-loop (v)
  (let ((d 0d0)) (declare (double-float d))
    (dotimes (i 3000) (incf d (svref v (mod i 100))))
    d))

(deftest-compiled-only double-accumulate-untyped-element.no-boxing
  (let ((v (make-array 100 :initial-element 1000003.5d0)))
    (%dau-big-loop v)
    ;; 3000 steps, 48 bytes a step before; none now
    (< (min-allocated-bytes (lambda () (%dau-big-loop v))) 20000))
  t)
