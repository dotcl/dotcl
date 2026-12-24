;;; (INCF N DELTA) and (DECF N DELTA) with DELTA an integer arithmetic tree of variables and numbers is
;;; N plus the tree computed as one expression, not N plus a temporary holding the tree. The values and the
;;; errors are those of the form with the temporary; this pins that over the edges of the fixnum range, and
;;; that the form no longer allocates a number per step.

(defmacro %iad-define (name typed delta)
  `(defun ,name (n a b)
     ,@(when typed '((declare (fixnum n a b))))
     (incf n ,delta)
     n))
(defmacro %iad-define-ref (name typed delta)
  `(defun ,name (n a b)
     ,@(when typed '((declare (fixnum n a b))))
     (let ((tmp ,delta)) (setq n (+ n tmp)))
     n))
(defmacro %iad-define-decf (name typed delta)
  `(defun ,name (n a b)
     ,@(when typed '((declare (fixnum n a b))))
     (decf n ,delta)
     n))
(defmacro %iad-define-decf-ref (name typed delta)
  `(defun ,name (n a b)
     ,@(when typed '((declare (fixnum n a b))))
     (let ((tmp ,delta)) (setq n (- n tmp)))
     n))

(%iad-define %iad-t1 t (+ a b)) (%iad-define-ref %iad-r1 t (+ a b))
(%iad-define %iad-t2 t (* a 2)) (%iad-define-ref %iad-r2 t (* a 2))
(%iad-define %iad-t3 t (- a (* b 3))) (%iad-define-ref %iad-r3 t (- a (* b 3)))
(%iad-define %iad-t4 t (1+ (* a b))) (%iad-define-ref %iad-r4 t (1+ (* a b)))
(%iad-define %iad-t5 t (* n a)) (%iad-define-ref %iad-r5 t (* n a))
(%iad-define %iad-u1 nil (+ a b)) (%iad-define-ref %iad-v1 nil (+ a b))
(%iad-define %iad-u2 nil (* a (- b 1))) (%iad-define-ref %iad-v2 nil (* a (- b 1)))
(%iad-define-decf %iad-d1 t (+ a (* b 2))) (%iad-define-decf-ref %iad-e1 t (+ a (* b 2)))
(%iad-define-decf %iad-d2 nil (- a b)) (%iad-define-decf-ref %iad-e2 nil (- a b))

(defun %iad-outcome (f n a b)
  (handler-case (funcall f n a b)
    (error () :error)))

(defparameter *iad-values*
  (list 0 1 -1 7 -7 1000003 (expt 2 31) (- (expt 2 31)) (expt 2 62) (- (expt 2 62))
        (1- (expt 2 62)) most-positive-fixnum most-negative-fixnum (1- most-positive-fixnum)
        (1+ most-negative-fixnum)))

(deftest incf-arith-delta.same-as-with-a-temporary
  (let ((bad '()) (n 0))
    (dolist (pair (list (cons #'%iad-t1 #'%iad-r1) (cons #'%iad-t2 #'%iad-r2) (cons #'%iad-t3 #'%iad-r3)
                        (cons #'%iad-t4 #'%iad-r4) (cons #'%iad-t5 #'%iad-r5) (cons #'%iad-u1 #'%iad-v1)
                        (cons #'%iad-u2 #'%iad-v2) (cons #'%iad-d1 #'%iad-e1) (cons #'%iad-d2 #'%iad-e2)))
      (dolist (x *iad-values*)
        (dolist (a *iad-values*)
          (dolist (b '(0 1 -1 3 -3 1000003 -1000003))
            (incf n)
            (let ((p (%iad-outcome (car pair) x a b)) (q (%iad-outcome (cdr pair) x a b)))
              (unless (eql p q) (push (list x a b p q) bad)))))))
    (list (length bad) (> n 1000)))
  (0 t))

;; The sum fits though the delta does not, and the other way round.
(defun %iad-edge1 (n) (declare (fixnum n)) (incf n (+ most-positive-fixnum 1)) n)
(defun %iad-edge2 (n) (declare (fixnum n)) (incf n (* 4 (expt 2 61))) n)
(defun %iad-edge3 (n) (declare (fixnum n)) (decf n (- most-negative-fixnum 0)) n)
(defun %iad-edge4 (n a) (declare (fixnum n a)) (incf n (* a a)) n)
(deftest incf-arith-delta.edges
  (list (%iad-outcome (lambda (n a b) (declare (ignore a b)) (%iad-edge1 n)) most-negative-fixnum 0 0)
        (%iad-outcome (lambda (n a b) (declare (ignore a b)) (%iad-edge2 n)) most-negative-fixnum 0 0)
        (%iad-outcome (lambda (n a b) (declare (ignore b)) (%iad-edge4 n a)) 1 3000000000 0)
        (%iad-outcome (lambda (n a b) (declare (ignore a b)) (%iad-edge3 n)) -1 0 0))
  (0 0 9000000000000000001 9223372036854775807))

;; A result outside the declared fixnum is an error where the code is compiled (the interpreters do not hold
;; a variable to its declaration).
(deftest-compiled-only incf-arith-delta.edges-declared-overflow
  (list (%iad-outcome (lambda (n a b) (declare (ignore a b)) (%iad-edge1 n)) 0 0 0)
        (%iad-outcome (lambda (n a b) (declare (ignore b)) (%iad-edge4 n a)) 1 4000000000 0))
  (:error :error))

;; The value of the form and the operands that keep the old expansion.
(deftest incf-arith-delta.value-and-other-operands
  (let ((n 5) (a 2) (v (vector 10)))
    (list (incf n (+ a 1)) (decf n (* a 2)) (incf n (aref v 0)) (incf n (the fixnum (* a 3)))
          n))
  (8 4 14 20 20))

(defvar *iad-special* 4)
(define-symbol-macro %iad-sm (+ 1 2))
(deftest incf-arith-delta.special-and-symbol-macro-operands
  (let ((n 1))
    (list (incf n (* *iad-special* 2)) (incf n %iad-sm) (let ((*iad-special* 10)) (incf n (+ *iad-special* 1)))))
  (9 12 23))

;; Evaluated once, for the delta that mentions the place.
(deftest incf-arith-delta.delta-mentions-the-place
  (let ((n 3) (m 4))
    (list (incf n (* n 2)) (decf m (+ m 1)) n m))
  (9 -1 9 -1))

(defun %iad-loop (m) (declare (fixnum m))
  (let ((n 0)) (declare (fixnum n))
    (dotimes (i m) (declare (fixnum i)) (incf n (+ i (* 2 i))) (decf n (1+ i)))
    n))
(defun %iad-floats (m) (declare (fixnum m))
  (let ((s 0d0) (x 1.5d0)) (declare (double-float s x))
    (dotimes (i m) (incf s (* x 2d0)) (decf s (- x 1d0)))
    s))
(deftest incf-arith-delta.loops
  (list (%iad-loop 1000) (%iad-floats 10))
  (998000 25.0d0))

(deftest-compiled-only incf-arith-delta.no-allocation
  (flet ((under (thunk) (funcall thunk) (< (min-allocated-bytes thunk 5) 1000)))
    (list (under (lambda () (%iad-loop 100000)))))
  (t))
