;;; FLOOR, TRUNCATE, CEILING and ROUND of a fixnum by a constant (or by a fixnum variable), the first value wanted: the
;;; quotient is computed on an int64 (a 32-bit divide when both operands are non-negative and below 2^32, a multiplication
;;; by the reciprocal when the divisor is a constant). The remainder, taken from the second value, is unchanged.
;;; The answers are those of SBCL.

(defmacro %ff-defs (name op)
  `(defun ,name (x)
     (declare (type (signed-byte 63) x))
     (list (,op x 60) (,op x -60) (,op x 7) (,op x -7) (,op x 8) (,op x -8) (,op x 1) (,op x -1) (,op x 2) (,op x 4294967296)
           (,op x -4294967296) (,op x 1000000007) (,op x 2305843009213693951) (,op x -2305843009213693951) (,op x 3))))
(%ff-defs %ff-floor floor)
(%ff-defs %ff-truncate truncate)
(%ff-defs %ff-ceiling ceiling)
(%ff-defs %ff-round round)

(defun %ff-vals ()
  (list 0 1 -1 2 -2 3 -3 29 30 31 59 60 61 -29 -30 -31 -59 -60 -61 89 90 -89 -90 4294967295 4294967296 4294967297 -4294967295 -4294967296
        -4294967297 2147483647 2147483648 1000000006 1000000007 1000000008 2305843009213693950 2305843009213693951 2305843009213693952
        -2305843009213693951 -2305843009213693952 -2305843009213693953 4611686018427387903 -4611686018427387904 123456789012 -123456789012))
(defun %ff-fold (h x) (mod (+ (* h 1000003) x) 2305843009213693951))
(defun %ff-all (fn)
  (let ((h 0) (n 0))
    (dolist (x (%ff-vals)) (dolist (q (funcall fn x)) (incf n) (setq h (%ff-fold h q))))
    (list n h)))

(deftest floor-family-fixnum.floor (%ff-all #'%ff-floor) (660 476851772855357851))
(deftest floor-family-fixnum.truncate (%ff-all #'%ff-truncate) (660 680739438968975386))
(deftest floor-family-fixnum.ceiling (%ff-all #'%ff-ceiling) (660 114411548671045893))
(deftest floor-family-fixnum.round (%ff-all #'%ff-round) (660 1942843624937785850))

(defun %ff-var (x d)
  (declare (type (signed-byte 63) x d))
  (list (floor x d) (truncate x d) (ceiling x d) (round x d)))
(defun %ff-pairs ()
  (let ((out nil))
    (dolist (x '(0 7 -7 59 60 -60 4294967297 -4294967297 4611686018427387903 -4611686018427387904))
      (dolist (d '(1 -1 7 -7 60 -60 4294967296 -4294967296 2305843009213693951 -2305843009213693951 4611686018427387903 -4611686018427387904))
        (push (%ff-var x d) out)))
    (nreverse out)))

(deftest floor-family-fixnum.variable-divisor
  (let ((h 0)) (dolist (l (%ff-pairs)) (dolist (q l) (setq h (%ff-fold h q)))) h)
  1926835518419847150)

(deftest floor-family-fixnum.division-by-zero
  (list (handler-case (%ff-var 5 0) (division-by-zero () :div0))
        (handler-case (let ((d (- 5 5))) (floor 7 d)) (division-by-zero () :div0))
        (handler-case (let ((d (- 5 5))) (round 7 d)) (division-by-zero () :div0))
        (handler-case (let ((d (- 5 5))) (ceiling 7 d)) (division-by-zero () :div0)))
  (:div0 :div0 :div0 :div0))

(defun %ff-two (x) (declare (type (signed-byte 63) x))
  (list (multiple-value-list (floor x 60)) (multiple-value-list (truncate x -7)) (multiple-value-list (ceiling x 8))
        (multiple-value-list (round x 60)) (+ 1 (floor x 60)) (- (ceiling x 60)) (* 2 (round x 7))))
(deftest floor-family-fixnum.second-value-and-arithmetic-contexts
  (mapcar #'%ff-two '(0 1 -1 59 60 61 -59 -60 -61 4294967297 -4294967297 4611686018427387903 -4611686018427387904 90 150 -90 -150))
  (((0 0) (0 0) (0 0) (0 0) 1 0 0) ((0 1) (0 1) (1 -7) (0 1) 1 -1 0) ((-1 59) (0 -1) (0 -1) (0 -1) 0 0 0) ((0 59) (-8 3) (8 -5) (1 -1) 1 -1 16) ((1 0) (-8 4) (8 -4) (1 0) 2 -1 18) ((1 1) (-8 5) (8 -3) (1 1) 2 -2 18) ((-1 1) (8 -3) (-7 -3) (-1 1) 0 0 -16) ((-1 0) (8 -4) (-7 -4) (-1 0) 0 1 -18) ((-2 59) (8 -5) (-7 -5) (-1 -1) -1 1 -18) ((71582788 17) (-613566756 5) (536870913 -7) (71582788 17) 71582789 -71582789 1227133514) ((-71582789 43) (613566756 -5) (-536870912 -1) (-71582788 -17) -71582788 71582788 -1227133514) ((76861433640456465 3) (-658812288346769700 3) (576460752303423488 -1) (76861433640456465 3) 76861433640456466 -76861433640456466 1317624576693539400) ((-76861433640456466 56) (658812288346769700 -4) (-576460752303423488 0) (-76861433640456465 -4) -76861433640456465 76861433640456465 -1317624576693539402) ((1 30) (-12 6) (12 -6) (2 -30) 2 -2 26) ((2 30) (-21 3) (19 -2) (2 30) 3 -3 42) ((-2 30) (12 -6) (-11 -2) (-2 30) -1 1 -26) ((-3 30) (21 -3) (-18 -6) (-2 -30) -2 2 -42)))

(defun %ff-untyped (x d) (list (floor x d) (truncate x d) (ceiling x d) (round x d)))
(deftest floor-family-fixnum.untyped-arguments
  (list (%ff-untyped (expt 2 70) 60) (%ff-untyped (- (expt 2 70)) 7) (%ff-untyped 7/2 2) (%ff-untyped 7.5d0 2) (%ff-untyped -7.5d0 2)
        (%ff-untyped 7 1/2) (%ff-untyped 100 (expt 2 70)) (%ff-untyped 5 2) (%ff-untyped 7 2) (%ff-untyped -5 2) (%ff-untyped -7 2) (%ff-untyped 3 2) (%ff-untyped -3 2))
  ((19676527011956855057 19676527011956855057 19676527011956855058 19676527011956855057) (-168655945816773043347 -168655945816773043346 -168655945816773043346 -168655945816773043346) (1 1 2 2) (3 3 4 4) (-4 -3 -3 -4) (14 14 14 14) (0 0 1 0) (2 2 3 2) (3 3 4 4) (-3 -2 -2 -2) (-4 -3 -3 -4) (1 1 2 2) (-2 -1 -1 -2)))

(defun %ff-ties (x) (declare (type (signed-byte 63) x)) (list (round x 2) (round x 4) (round x -2) (round x 10)))
(deftest floor-family-fixnum.round-ties-to-even
  (mapcar #'%ff-ties '(0 1 -1 2 3 -3 5 -5 6 7 -7 25 -25 35 -35 45 -45))
  ((0 0 0 0) (0 0 0 0) (0 0 0 0) (1 0 -1 0) (2 1 -2 0) (-2 -1 2 0) (2 1 -2 0) (-2 -1 2 0) (3 2 -3 1) (4 2 -4 1) (-4 -2 4 -1) (12 6 -12 2) (-12 -6 12 -2) (18 9 -18 4) (-18 -9 18 -4) (22 11 -22 4) (-22 -11 22 -4)))
