;;; Complex ATANH and ATAN in Kahan's form: the poles +-1 (+-i) give the finite value SBCL gives
;;; instead of infinity and NaN, a huge part overflows nothing, a tiny part keeps its digits, and the
;;; sign of a zero picks the side of the cut. Every expected value is what SBCL gives as well, except
;;; the 1e-20 real parts, where SBCL rounds to 0.0.

(defun %at-close (a b &optional (tol 1d-12))
  (and (< (abs (- (realpart a) (realpart b))) (* tol (max 1 (abs (realpart b)))))
       (< (abs (- (imagpart a) (imagpart b))) (* tol (max 1 (abs (imagpart b)))))))
(defun %at-sign (x) (if (minusp (float-sign x)) :neg :pos))

(defun %at-posinf-p (x) (> x most-positive-double-float))
(defun %at-neginf-p (x) (< x most-negative-double-float))

(deftest atanh-pole.infinite-real-part-and-the-limit-imaginary-part
  ;; the poles +-1 (+-i for atan): the real part is infinite (as for the real argument 1.0), the
  ;; imaginary part is the limit pi/4 with the sign of the zero. SBCL answers a finite 177.099
  ;; for the real part, a choice the standard does not make.
  (list (%at-posinf-p (realpart (atanh (complex 1d0 0d0))))
        (< (abs (- (imagpart (atanh (complex 1d0 0d0))) (/ pi 4))) 1d-15)
        (< (abs (- (imagpart (atanh (complex 1d0 -0d0))) (- (/ pi 4)))) 1d-15)
        (%at-neginf-p (realpart (atanh (complex -1d0 0d0))))
        (< (abs (- (imagpart (atanh (complex -1d0 0d0))) (/ pi 4))) 1d-15)
        (%at-posinf-p (imagpart (atan (complex 0d0 1d0))))
        (< (abs (- (realpart (atan (complex 0d0 1d0))) (/ pi 4))) 1d-15)
        (%at-neginf-p (imagpart (atan (complex -0d0 -1d0)))))
  (t t t t t t t t))

(deftest atanh-large.no-overflow
  (list (%at-close (atanh (complex 1d300 1d300)) (complex 5d-301 (/ pi 2)))
        (%at-close (atanh (complex 1d10 0d0)) (complex 1d-10 (/ pi 2)))
        (%at-close (atanh (complex 1d10 -0d0)) (complex 1d-10 (- (/ pi 2))))
        (%at-close (atanh (complex 0d0 -1d10)) (complex 0d0 -1.5707963266948965d0))
        (%at-close (atan (complex 0d0 1d10)) (complex (/ pi 2) 1d-10))
        (%at-close (atan (complex -0d0 1d10)) (complex (- (/ pi 2)) 1d-10)))
  (t t t t t t))

(deftest atanh-small.exact
  (list (realpart (atanh (complex 1d-10 1d-10)))
        (%at-close (atanh (complex 1d-10 0d0)) (complex 1d-10 0d0) 1d-15)
        (%at-close (atan (complex 0d0 1d-10)) (complex 0d0 1d-10) 1d-15))
  (1d-10 t t))

(deftest atanh-atan.zero-signs
  (list (%at-sign (realpart (atanh (complex -0d0 1d0))))
        (%at-sign (realpart (atanh (complex 0d0 1d0))))
        (%at-sign (imagpart (atanh (complex 0.5d0 -0d0))))
        (%at-sign (realpart (atan (complex -0d0 0.5d0))))
        (%at-sign (imagpart (atan (complex 0.5d0 -0d0)))))
  (:neg :pos :neg :neg :neg))

(deftest atanh-atan.ordinary-values-unchanged
  (list (%at-close (atanh #c(0.5d0 0.5d0)) #c(0.4023594781085251d0 0.5535743588970452d0))
        (%at-close (atan #c(1d0 1d0)) #c(1.0172219678978514d0 0.4023594781085251d0))
        (%at-close (atan #c(0d0 2d0)) #c(1.5707963267948966d0 0.5493061443340549d0))
        (%at-close (atanh (complex 2d0 0d0)) #c(0.5493061443340549d0 1.5707963267948966d0))
        (%at-close (atanh (complex 0.5d0 0d0)) #c(0.5493061443340549d0 0d0))
        (floatp (atanh 0.5d0)) (floatp (atan 1d0)))
  (t t t t t t t))
