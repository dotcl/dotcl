;;; Calls of DEFUNs whose parameters are declared FIXNUM (FUNCALL, APPLY, MAPCAR, another form): the values, the checks of the
;;; arguments, tail calls, multiple values and redefinition are the same whichever entry a function has.

(setf dotcl:*save-sil* t)

(defun %dfc-inc (x) (declare (fixnum x)) (the fixnum (1+ x)))
(defun %dfc-add (x y) (declare (fixnum x y)) (the fixnum (+ x y)))
(defun %dfc-id (x) (declare (fixnum x)) x)
(defun %dfc-loop (n acc) (declare (fixnum n acc)) (if (zerop n) acc (%dfc-loop (1- n) (the fixnum (+ acc 2)))))
(defun %dfc-two (x) (declare (fixnum x)) (values x (the fixnum (1+ x))))
(defun %dfc-fast (x) (declare (fixnum x) (optimize (speed 3) (safety 0))) (the fixnum (+ x 3)))
(defun %dfc-safe (x) (declare (fixnum x) (optimize (safety 3))) (the fixnum (+ x 3)))
(defun %dfc-untyped (x) (the fixnum (1+ x)))
(defun %dfc-caller (n) (let ((s 0)) (declare (fixnum s)) (dotimes (i n s) (setq s (logand (+ s (%dfc-inc i) (%dfc-add i 1)) 255)))))
(defun %dfc-sil (fn) (%flat-text (dotcl:function-sil fn)))

(deftest %dfc-values
  (list (%dfc-inc 41) (%dfc-add -5 7) (%dfc-id 9) (%dfc-inc 0) (%dfc-inc -1)
        (%dfc-inc 4611686018427387903) (%dfc-add 4611686018427387903 4611686018427387903)
        (%dfc-fast 4) (%dfc-safe 4) (%dfc-untyped 1)
        (funcall #'%dfc-inc 10) (apply #'%dfc-add '(3 4)) (funcall (symbol-function '%dfc-id) 77)
        (mapcar #'%dfc-inc '(1 2 3))
        (%dfc-caller 1000))
  (42 2 9 1 0 4611686018427387904 9223372036854775806 7 7 2 11 7 77 (2 3 4) 40))

(deftest %dfc-argument-checks
  (list (handler-case (funcall #'%dfc-inc "a") (type-error () :type-error))
        (handler-case (funcall #'%dfc-inc 1.5) (type-error () :type-error))
        (handler-case (apply #'%dfc-add '(1 :x)) (type-error () :type-error))
        (handler-case (funcall #'%dfc-id (expt 2 70)) (type-error () :type-error))
        (handler-case (funcall #'%dfc-safe nil) (type-error () :type-error))
        (handler-case (funcall #'%dfc-inc) (error () :arity-error))
        (handler-case (funcall #'%dfc-inc 1 2) (error () :arity-error)))
  (:type-error :type-error :type-error :type-error :type-error :arity-error :arity-error))

(deftest %dfc-tail-calls-multiple-values-redefinition
  (list (%dfc-loop 1000000 0)
        (multiple-value-list (%dfc-two 5))
        (progn (defun %dfc-redef (x) (declare (fixnum x)) (the fixnum (+ x 1)))
               (list (funcall #'%dfc-redef 1)
                     (progn (defun %dfc-redef (x) (declare (fixnum x)) (the fixnum (* x 10)))
                            (funcall #'%dfc-redef 3))
                     (progn (defun %dfc-redef (x) x) (funcall #'%dfc-redef :any)))))
  (2000000 (5 6) (2 30 :any)))

(setf dotcl:*save-sil* nil)
