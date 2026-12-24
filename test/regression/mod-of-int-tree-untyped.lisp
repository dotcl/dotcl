;;; (MOD|REM TREE D) where the operands are not declared: each is a fixnum at run time (the sum, product or
;;; difference is taken on int64 with an overflow check) or something else (a bignum, a ratio, a float, a
;;; non-number), which the generic operations treat as they always did. The answers are those of SBCL.

(defun %mu-vals () (list 0 1 -1 7 -7 2305843009213693951 -2305843009213693952 4611686018427387903 (expt 2 70) (- (expt 2 70)) 7/2 1.5d0 -2.5d0))
(defun %mu-divs () (list 1 -1 7 -7 60 1000000007 4611686018427387903 -4611686018427387904 (expt 2 64) 3/2 2.5d0))
(defun %mu-fn (a b d)
  (list (mod (+ a b) d) (rem (+ a b) d) (mod (* a b) d) (rem (* a b) d) (mod (- a (* b b)) d)
        (rem (+ (* a 31) b) d) (mod (+ (* a 31) b) 1000003)))
(defun %mu-err (thunk) (handler-case (funcall thunk) (division-by-zero () :div0) (error () :error)))
(defun %mu-fold (h x)
  (let ((v (cond ((integerp x) x) ((eq x :div0) 17) ((eq x :error) 19) ((rationalp x) (+ (numerator x) (* 3 (denominator x))))
                 ((floatp x) (round (* x 1000))) (t 23))))
    (mod (+ (* h 1000003) v) 2305843009213693951)))
(defun %mu-all ()
  (let ((h 0) (n 0))
    (dolist (a (%mu-vals))
      (dolist (b (%mu-vals))
        (dolist (d (%mu-divs))
          (let ((r (%mu-err (lambda () (%mu-fn a b d)))))
            (incf n)
            (if (listp r) (dolist (x r) (setq h (%mu-fold h x))) (setq h (%mu-fold h r)))))))
    (list n h)))

(deftest mod-of-int-tree-untyped.grid
  (%mu-all)
  (1859 669442857300532591))

(defun %mu-fix (a i d) (mod (+ a i) d))
(defun %mu-hash (h c size) (mod (+ (* h 31) c) size))
(defun %mu-rem (a b n) (rem (* a b) n))

(deftest mod-of-int-tree-untyped.the-shapes-of-the-hash-and-the-ring
  (list (%mu-fix 10 5 7) (%mu-fix -10 5 7) (%mu-fix 10 5 -7) (%mu-fix 4611686018427387903 1 1000) (%mu-fix -4611686018427387904 -1 1000)
        (%mu-hash 123456789 97 1024) (%mu-hash 4611686018427387903 255 65536) (%mu-hash -4611686018427387904 255 65536)
        (%mu-rem 123456789 987654321 1000003) (%mu-rem -123456789 987654321 1000003) (%mu-rem 4611686018427387903 4611686018427387903 97)
        (%mu-rem -4611686018427387904 -4611686018427387904 97) (%mu-rem (expt 2 70) 3 1000) (%mu-fix (expt 2 70) 1 1000))
  (1 2 -6 904 95 492 224 255 839324 -839324 3 81 272 425))

(deftest mod-of-int-tree-untyped.errors
  (list (handler-case (%mu-fix 1 2 0) (division-by-zero () :div0))
        (handler-case (%mu-hash 1 2 0) (division-by-zero () :div0))
        (handler-case (%mu-rem 1 2 0) (division-by-zero () :div0))
        (handler-case (%mu-fix 'a 2 7) (type-error () :type-error))
        (handler-case (%mu-fix 1 "x" 7) (type-error () :type-error))
        (handler-case (%mu-fix 1 2 'z) (type-error () :type-error)))
  (:DIV0 :DIV0 :DIV0 :TYPE-ERROR :TYPE-ERROR :TYPE-ERROR))

;;; A linear congruential generator on a special variable: (MOD (+ (* S K) C) 2^31) is a wrapped multiply on 64 bits
;;; (the modulus is a power of two); the same shape with a divisor that is not a power of two takes the checked int64 sum.
(defvar *mu-seed* 1)
(defun %mu-lcg () (setq *mu-seed* (mod (+ (* *mu-seed* 1103515245) 12345) 2147483648)))
(defun %mu-lcg-odd () (setq *mu-seed* (mod (+ (* *mu-seed* 1103515245) 12345) 2147483647)))

(deftest mod-of-int-tree-untyped.lcg-on-a-special-variable
  (list (progn (setq *mu-seed* 1) (loop repeat 8 collect (%mu-lcg)))
        (progn (setq *mu-seed* 1) (loop repeat 8 collect (%mu-lcg-odd)))
        (progn (setq *mu-seed* 2147483647) (%mu-lcg))
        (progn (setq *mu-seed* (expt 2 70)) (%mu-lcg-odd)))
  ((1103527590 377401575 662824084 1147902781 2035015474 368800899 1508029952 486256185)
   (1103527590 944465040 1695244727 1008001095 235077491 776026401 964188548 19180611) 1043980748 1179557308))
