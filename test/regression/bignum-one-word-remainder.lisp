;;; A bignum reduced by a one-word divisor takes the remainder in 64-bit limbs rather
;;; than through BigInteger; MOD and REM answer what FLOOR and TRUNCATE answer.

(defparameter *bowr-values*
  (list 0 1 -1 123456789012345678 -123456789012345678
        #.(1- (expt 2 64)) #.(expt 2 64) #.(1+ (expt 2 64))
        #.(expt 2 127) #.(1+ (expt 2 128)) #.(- (expt 2 128))
        (+ (expt 2 200) 123456789) (- (expt 2 200) 123456789)
        (expt 2 1000) (+ (expt 3 1000) (expt 2 500))
        (expt 2 4000) (+ (expt 2 4000) (expt 2 2001) 1)))

(defparameter *bowr-divisors*
  (list 1 -1 3 -3 12345678901 #.(expt 2 63) #.(- (expt 2 63))
        #.(1- (expt 2 64)) #.(- (1- (expt 2 64)))))

(deftest bignum-one-word-remainder.mod-rem-match-floor-truncate
  (let ((bad 0))
    (dolist (x *bowr-values*)
      (dolist (d *bowr-divisors*)
        (multiple-value-bind (q r) (floor x d)
          (unless (and (= (mod x d) r) (= x (+ (* q d) r))) (incf bad)))
        (multiple-value-bind (q r) (truncate x d)
          (unless (and (= (rem x d) r) (= x (+ (* q d) r))) (incf bad)))))
    bad)
  0)

(deftest bignum-one-word-remainder.mod-rem-known
  (list (mod (expt 2 200) 12345678901)
        (mod (- (expt 2 200)) 12345678901)
        (mod (expt 2 200) -12345678901)
        (rem (- (expt 2 200)) -12345678901)
        (mod (expt 2 200) (1- (expt 2 64)))
        (rem (- (expt 2 200)) (1- (expt 2 64))))
  (8035470526 4310208375 -4310208375 -8035470526 256 -256))
