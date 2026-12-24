;;; (EXPT integer integer) with a power of two as the base is a shift, and a result too large to build is an
;;; error at once (never a long computation): values, signs, the exponent and result limits.

(defun ept-expt (b n) (expt b n))
(defun ept-kind (thunk)
  (handler-case (funcall thunk)
    (storage-condition () :storage-condition)
    (error () :error)))

(deftest expt-power-of-two.small-values
  (list (ept-expt 2 0) (ept-expt 2 1) (ept-expt 2 10) (ept-expt 2 62) (ept-expt 2 63) (ept-expt 2 64) (ept-expt 4 3) (ept-expt 8 21)
        (ept-expt 16 16) (ept-expt -2 3) (ept-expt -2 4) (ept-expt -4 3) (ept-expt -8 5) (ept-expt 1024 3))
  (1 2 1024 4611686018427387904 9223372036854775808 18446744073709551616 64 9223372036854775808
   18446744073709551616 -8 16 -64 -32768 1073741824))

(deftest expt-power-of-two.agrees-with-multiplication
  (loop for b in '(2 4 8 16 32 1024 -2 -4 -8 -16 3 5 -3 6 10)
        always (loop for n from 0 to 70
                     always (= (ept-expt b n)
                               (let ((r 1)) (dotimes (i n r) (setq r (* r b)))))))
  t)

(deftest expt-power-of-two.big-results
  (list (integer-length (ept-expt 2 20000000))
        (integer-length (ept-expt 4 20000000))
        (integer-length (ept-expt 8 1000000))
        (integer-length (ept-expt 1024 2000000))
        (integer-length (ept-expt -2 20000001))
        (minusp (ept-expt -2 20000001))
        (plusp (ept-expt -2 20000000))
        (logcount (ept-expt 2 20000000)))
  (20000001 40000001 3000001 20000001 20000001 t t 1))

(deftest expt-power-of-two.base-one-zero-minus-one-and-negative-exponents
  (list (ept-expt 1 (expt 10 400)) (ept-expt 0 (expt 10 400)) (ept-expt -1 (expt 10 400)) (ept-expt -1 (1+ (expt 10 400)))
        (ept-expt 4 -3) (ept-expt -2 -3) (ept-expt 0 5))
  (1 0 1 -1 1/64 -1/8 0))

(deftest expt-power-of-two.too-large-is-an-error-at-once
  (list (ept-kind (lambda () (ept-expt 2 (expt 10 400))))
        (ept-kind (lambda () (ept-expt 2 (expt 2 31))))
        (ept-kind (lambda () (ept-expt 2 2147483647)))
        (ept-kind (lambda () (ept-expt 4 1500000000)))
        (ept-kind (lambda () (ept-expt -2 (expt 10 400))))
        (ept-kind (lambda () (ept-expt 3 (expt 10 400)))))
  (:storage-condition :storage-condition :storage-condition :storage-condition :storage-condition :storage-condition))

(deftest expt-power-of-two.floats-and-ratios-are-unchanged
  (list (ept-expt 2.0 10) (ept-expt 2d0 -2) (ept-expt 1/2 3) (ept-expt 1/4 2)
        (ept-kind (lambda () (ept-expt 2.0 (expt 10 400))))
        (ept-expt 2 3.0) (ept-expt 2 -1))
  (1024.0 0.25d0 1/8 1/16 :error 8.0 1/2))
