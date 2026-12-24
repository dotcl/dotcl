;;; A call of a function of seven or eight arguments whose values are read (multiple-value-bind,
;;; multiple-value-list, nth-value) passes the value mode like the calls of up to six arguments
;;; do, so it builds no multiple-values object per call. The values are the ones the callee returns.

(defun %m7 (a b c d e f g) (values (+ a b c d e f g) a))
(defun %m8 (a b c d e f g h) (values (+ a b c d e f g h) h (list a)))
(defun %m7-none (a b c d e f g) (declare (ignore a b c d e f g)) (values))
(defun %m8-tail (a b c d e f g h) (if (< a 0) (%m8-tail (1+ a) b c d e f g h) (%m8 a b c d e f g h)))

(deftest mv-call-seven-eight-args.values
  (list (multiple-value-list (%m7 1 2 3 4 5 6 7))
        (multiple-value-list (%m8 1 2 3 4 5 6 7 8))
        (multiple-value-list (%m7-none 1 2 3 4 5 6 7))
        (multiple-value-bind (x y z) (%m8 1 2 3 4 5 6 7 8) (list x y z))
        (nth-value 1 (%m7 1 2 3 4 5 6 7))
        (multiple-value-list (%m8-tail -3 2 3 4 5 6 7 8))
        (+ (%m7 1 1 1 1 1 1 1) 1))
  ((28 1) (36 8 (1)) () (36 8 (1)) 1 (35 8 (0)) 8))

(defun %m-alloc (thunk)
  (funcall thunk)
  (min-allocated-bytes-logged thunk 3))

(defun %m7-loop (n)
  (declare (fixnum n))
  (let ((s 0))
    (declare (fixnum s))
    (dotimes (i n) (multiple-value-bind (x y) (%m7 1 2 3 4 5 6 7) (setq s (+ s x y))))
    s))

(deftest-compiled-only mv-call-seven-eight-args.no-values-object
  (< (%m-alloc (lambda () (%m7-loop 2000))) 20000)
  t)
