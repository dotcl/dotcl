;;; An integer too large for the float a function makes of it, or a result of such an integer too large for
;;; the single-float it is made into, is a FLOATING-POINT-OVERFLOW, not a single or double infinity.

(defun bfo-sqrt (x) (sqrt x))
(defun bfo-expt (b p) (expt b p))
(defun bfo-div (a b) (/ a b))
(defun bfo-kind (thunk)
  (handler-case (let ((v (funcall thunk))) (if (and (floatp v) (or (> (abs v) most-positive-double-float))) :infinity v))
    (floating-point-overflow () :overflow)
    (error (e) (type-of e))))

(deftest bignum-float-overflow.sqrt-boundaries
  (list (bfo-kind (lambda () (bfo-sqrt (expt 10 40))))          ; fits a double, the root fits a single
        (bfo-kind (lambda () (bfo-sqrt (expt 10 76))))          ; the root is 1e38, the largest decade a single holds
        (bfo-kind (lambda () (bfo-sqrt (expt 10 78))))          ; the root 1e39 does not fit a single
        (bfo-kind (lambda () (bfo-sqrt (expt 10 200))))
        (bfo-kind (lambda () (bfo-sqrt (expt 10 400))))         ; not a double
        (bfo-kind (lambda () (bfo-sqrt (- (expt 10 200)))))     ; the imaginary root is too large
        (bfo-kind (lambda () (bfo-sqrt (expt 2 10000))))
        (bfo-kind (lambda () (bfo-sqrt 0)))
        (bfo-kind (lambda () (bfo-sqrt 16)))
        (bfo-kind (lambda () (bfo-sqrt (expt 10 200)))))
  (1.0e20 1.0e38 :overflow :overflow :overflow :overflow :overflow 0.0 4.0 :overflow))

(deftest bignum-float-overflow.sqrt-of-a-double-is-unchanged
  (list (bfo-sqrt 1d300) (bfo-sqrt 4d0) (bfo-sqrt 1d200) (handler-case (bfo-sqrt (float (expt 10 200) 1d0)) (error () :error)))
  (1d150 2d0 1d100 1d100))

(deftest bignum-float-overflow.expt-boundaries
  (list (bfo-kind (lambda () (bfo-expt (expt 10 200) 0.5)))
        (bfo-kind (lambda () (bfo-expt (expt 10 200) 1/2)))
        (bfo-kind (lambda () (bfo-expt (expt 10 400) 0.5d0)))
        (bfo-kind (lambda () (bfo-expt (expt 10 20) 0.5)))
        (bfo-kind (lambda () (bfo-expt (expt 10 200) 0.5d0)))
        (bfo-kind (lambda () (bfo-expt 4 0.5)))
        (bfo-kind (lambda () (bfo-expt (expt 10 20) 2))))
  (:overflow :overflow :overflow 1.0e10 1d100 2.0 #.(expt 10 40)))

(deftest bignum-float-overflow.division-by-a-double
  (list (bfo-kind (lambda () (bfo-div (expt 10 400) 3d0)))
        (bfo-kind (lambda () (bfo-div 3d0 (expt 10 400))))
        (bfo-kind (lambda () (bfo-div (- (expt 10 400)) 3d0)))
        (bfo-kind (lambda () (bfo-div (expt 10 300) 4d0)))
        (bfo-kind (lambda () (bfo-div 8d0 (expt 10 300))))
        (bfo-kind (lambda () (bfo-div 7 2d0)))
        (bfo-kind (lambda () (bfo-div 1d0 0d0))))
  (:overflow :overflow :overflow 2.5d299 8d-300 3.5d0 :infinity))

(deftest bignum-float-overflow.the-conversions-still-signal
  (list (bfo-kind (lambda () (float (expt 10 400))))
        (bfo-kind (lambda () (float (expt 10 400) 1d0)))
        (bfo-kind (lambda () (+ (expt 10 400) 1d0)))
        (bfo-kind (lambda () (sin (expt 10 400))))
        (bfo-kind (lambda () (exp (expt 10 400))))
        (bfo-kind (lambda () (float (expt 10 30)))))
  (:overflow :overflow :overflow :overflow :overflow 1.0e30))
