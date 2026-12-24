;;; + - * / = < floor truncate 1+ 1- numerator denominator on ratios whose parts fit a long (and the neighbours that
;;; do not: most-negative longs, products past 2^64, bignum parts) agree with SBCL on every pair of a boundary set.

(defun %rs-vals ()
  (list 0 1 -1 2 -7 1/2 -1/2 3/7 -3/7 7/3 -7/3 999/1000 1/1000 2/3 -5/6 1000000007/998244353 -1000000007/998244353
        1099511627776/1099511627775 -1099511627775/1099511627777 4611686018427387903 -4611686018427387904
        9223372036854775807 -9223372036854775808 1/9223372036854775807 -1/9223372036854775807
        9223372036854775807/2 -9223372036854775807/3 9223372036854775806/9223372036854775807
        -9223372036854775808/3 3/9223372036854775807 1/18446744073709551616 18446744073709551617/2
        100000000000000000000 -100000000000000000001/7 4294967296/4294967295 4294967295/4294967296
        3037000500/3037000501 -3037000501/3037000500))
(defun %rs-err (thunk) (handler-case (funcall thunk) (division-by-zero () :div0) (error () :error)))
(defun %rs-fold (h x)
  (let ((v (cond ((integerp x) x) ((rationalp x) (+ (* 31 (numerator x)) (denominator x))) ((eq x :div0) 17) ((eq x t) 3) ((null x) 5) (t 19))))
    (mod (+ (* h 1000003) v) 2305843009213693951)))
(defun %rs-all ()
  (let ((h 0) (n 0) (samples '()) (vals (%rs-vals)))
    (dolist (a vals)
      (dolist (b vals)
        (dolist (r (list (%rs-err (lambda () (+ a b))) (%rs-err (lambda () (- a b))) (%rs-err (lambda () (* a b)))
                         (%rs-err (lambda () (/ a b))) (= a b) (< a b) (> a b) (<= a b)
                         (%rs-err (lambda () (multiple-value-list (floor a b))))
                         (%rs-err (lambda () (multiple-value-list (truncate a b))))))
          (incf n)
          (when (member n '(5 1000 2468 5000 9999 12345)) (push r samples))
          (if (listp r) (dolist (x r) (setq h (%rs-fold h x))) (setq h (%rs-fold h r))))))
    (dolist (a vals)
      (dolist (r (list (multiple-value-list (floor a)) (multiple-value-list (truncate a)) (1+ a) (1- a) (numerator a)
                       (denominator a) (- a) (abs a) (* a 7) (+ a 1/3)))
        (incf n)
        (if (listp r) (dolist (x r) (setq h (%rs-fold h x))) (setq h (%rs-fold h r)))))
    (list n h (reverse samples))))
(deftest ratio-small-arith.pairs
  (%rs-all)
  (14820 1325076372318525539
   (T (-9223372036854775807 0) NIL (1 1/6) (-3077534880498757360 23/75) NIL)))
(deftest ratio-small-arith.div-zero
  (list (%rs-err (lambda () (/ 1 0))) (%rs-err (lambda () (/ 1/2 0))) (%rs-err (lambda () (/ 1/2 (- 1/2 1/2))))
        (%rs-err (lambda () (floor 3/7 0))))
  (:div0 :div0 :div0 :div0))
(deftest ratio-small-arith.expt
  (list (expt 2/3 5) (expt -2/3 3) (expt 2/3 -2) (expt 1000/999 40) (expt 3/2 0) (expt -7/3 -3))
  (32/243 -8/27 9/4 1000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000/960770210735811813072091474301403423887258426520317106959703192233099499846201662525947166006045277722083380120779960001  1 -27/343))
(deftest ratio-small-arith.reduce
  (list (+ 1/6 1/3) (- 1/6 1/6) (* 2/3 3/2) (/ 3/4 3/4) (+ 1/2 1/2) (* 6/7 7/6) (+ 1/3 2/3) (- 1/3 4/3) (floor 7/2) (floor -7/2)
        (truncate -7/2) (numerator 6/4) (denominator -6/4) (+ 9223372036854775807/2 1/2) (* 9223372036854775807/2 2))
  (1/2 0 1 1 1 1 1 -1 3 -4 -3 3 2 4611686018427387904 9223372036854775807))
