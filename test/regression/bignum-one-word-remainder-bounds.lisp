;;; MOD and REM of a bignum by a fixnum, over dividends at the edges of 64-bit limbs (2^k - 1, 2^k, 2^k + 1 for
;;; the limb boundaries and well past them, both signs) and divisors at the edges of 32 and 64 bits (both
;;; signs, and the most negative fixnum). The sums are the values SBCL gives for the same matrix.

(defparameter *bowb-dividends*
  (let ((l '()))
    (dolist (k '(0 1 31 32 33 62 63 64 65 127 128 129 191 192 193 255 256 257 1000 4000 8191 8192 8193 16383 16384 16385))
      (dolist (delta '(-1 0 1))
        (let ((v (+ (expt 2 k) delta))) (push v l) (push (- v) l))))
    (push 0 l)
    (push (+ (expt 3 500) (expt 7 300)) l)
    (push (- (expt 10 400) 12345) l)
    (remove-duplicates l)))

(defparameter *bowb-divisors*
  '(1 -1 2 -2 3 -3 7 -7 10 12345678901 -12345678901 4294967295 4294967296 4294967297 -4294967296
    4611686018427387903 4611686018427387904 -4611686018427387904 9223372036854775807 -9223372036854775807
    9223372036854775808 -9223372036854775808 18446744073709551615 -18446744073709551615
    18446744073709551616 -18446744073709551616 18446744073709551617 1000000007))

(deftest bignum-one-word-remainder-bounds.matrix-sums
  (let ((sm 0) (sr 0) (n 0))
    (dolist (x *bowb-dividends*)
      (dolist (d *bowb-divisors*)
        (let ((m (mod x d)) (r (rem x d)))
          (incf n)
          (setf sm (mod (+ sm (* (1+ (mod n 997)) m)) (expt 2 127))
                sr (mod (+ sr (* (1+ (mod n 991)) r)) (expt 2 127))))))
    (list n sm sr))
  (4284 749290198839371076618621 39791527957654914454277))

(deftest bignum-one-word-remainder-bounds.known-values
  (list (mod (expt 2 4000) 18446744073709551557)
        (rem (- (expt 2 8193) 1) -9223372036854775808)
        (mod (- (expt 2 64)) 9223372036854775807)
        (mod (expt 2 200) -9223372036854775808)
        (rem (expt 10 400) 4294967296)
        (mod (- (expt 2 100)) 1000000007)
        (rem (- (expt 2 100)) 1000000007)
        (mod (expt 2 100) -1000000007))
  (12921510240798257797 9223372036854775807 9223372036854775805 0 0 23628722 -976371285 -23628722))

(deftest bignum-one-word-remainder-bounds.signs-and-identities
  (let ((bad 0))
    (dolist (x *bowb-dividends*)
      (dolist (d *bowb-divisors*)
        (let ((m (mod x d)) (r (rem x d)))
          (unless (or (zerop m) (eq (plusp m) (plusp d))) (incf bad))
          (unless (or (zerop r) (eq (plusp r) (plusp x))) (incf bad))
          (unless (< (abs m) (abs d)) (incf bad))
          (unless (< (abs r) (abs d)) (incf bad))
          (unless (zerop (mod (- x m) d)) (incf bad)))))
    bad)
  0)

(deftest bignum-one-word-remainder-bounds.bignum-divisor-and-errors
  (list (mod (expt 2 200) (expt 2 70))
        (rem (- (expt 2 200)) (+ (expt 2 70) 1))
        (mod (expt 2 64) (expt 2 64))
        (mod (- (expt 2 64)) (expt 2 64))
        (mod 5 (expt 2 100))
        (mod -5 (expt 2 100))
        (handler-case (mod (expt 2 100) 0) (division-by-zero () :div0))
        (handler-case (rem (expt 2 100) 0) (division-by-zero () :div0))
        (mod (expt 2 100) 1.0d0)
        (mod (expt 2 100) 7/3))
  (0 -1152921504606846976 0 0 5 1267650600228229401496703205371 :div0 :div0 0.0d0 2))
