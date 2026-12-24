;;; (LOGCOUNT X), (INTEGER-LENGTH X) and (GCD X Y) of fixnum-typed operands are computed on raw
;;; int64s: no Fixnum is allocated for the argument or for a running sum of the results. They
;;; allocated about 70 bytes a call, and ran 5 to 40 times slower than SBCL's inline versions.
;;; The answers are the generic functions' answers, including the extremes.

(defun %flg-generic (name &rest args) (apply (symbol-function name) args))

(defun %flg-typed (x)
  (declare (fixnum x))
  (list (logcount x) (integer-length x)))

(defun %flg-gcd (a b)
  (declare (type (integer -1000000000000 1000000000000) a b))
  (gcd a b))

(deftest fixnum-logcount-integer-length-gcd.same-as-generic
  (let ((xs (list 0 1 -1 2 -2 255 -256 1023 123456789 -123456789 most-positive-fixnum most-negative-fixnum
                  (ash 1 40) (- (ash 1 40)) (1- (ash 1 62)) (- (1+ (ash 1 62))))))
    (loop for x in xs
          always (equal (%flg-typed x)
                        (list (%flg-generic 'logcount x) (%flg-generic 'integer-length x)))))
  t)

(deftest fixnum-logcount-integer-length-gcd.gcd-same-as-generic
  (let ((pairs '((0 0) (0 7) (7 0) (12 18) (-12 18) (12 -18) (-12 -18) (360360 1001) (1 1)
                 (1000000000000 -999999999999) (-1000000000000 1000000000000))))
    (loop for (a b) in pairs always (= (%flg-gcd a b) (%flg-generic 'gcd a b))))
  t)

(deftest fixnum-logcount-integer-length-gcd.bignum-operands-unchanged
  (list (logcount (expt 2 70)) (integer-length (expt 2 70)) (gcd (expt 2 70) (expt 6 30))
        (= (gcd most-negative-fixnum 0) (- most-negative-fixnum))
        (= (gcd 0 most-negative-fixnum) (- most-negative-fixnum)))
  (1 71 1073741824 t t))

(deftest fixnum-logcount-integer-length-gcd.sum-in-a-loop
  (let ((s 0) (g 0) (l 0))
    (declare (fixnum s g l))
    (dotimes (i 10000) (incf s (logcount i)) (incf l (integer-length i)) (incf g (gcd i 360)))
    (list s l g))
  (64608 123617 105138))

(defun %flg-loop ()
  (let ((s 0)) (declare (fixnum s))
    (loop for i of-type fixnum from 1000000 below 1001000
          do (incf s (+ (logcount i) (integer-length i) (gcd i 360))))
    s))

(deftest-compiled-only fixnum-logcount-integer-length-gcd.no-boxing
  (progn (%flg-loop)
         ;; about 70 bytes a call, 3 calls an iteration, before; none now
         (< (min-allocated-bytes #'%flg-loop) 20000))
  t)
