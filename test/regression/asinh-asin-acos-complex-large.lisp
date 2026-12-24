;;; ASINH, ASIN and ACOS of a complex number with a huge or a tiny part: no overflow and no loss of
;;; every digit to cancellation (asinh of a large negative part was -infinity, asin of a large
;;; imaginary part NaN, a tiny part carried an error of 1e-8); the cuts lie where the other
;;; implementations put them. Every expected value is what SBCL gives as well.

(defun %ac-close (a b &optional (tol 1d-12))
  (and (< (abs (- (realpart a) (realpart b))) (* tol (max 1 (abs (realpart b)))))
       (< (abs (- (imagpart a) (imagpart b))) (* tol (max 1 (abs (imagpart b)))))))

(deftest asinh-large.negative-and-imaginary-axis
  (list (%ac-close (asinh (complex 0d0 -1d10)) (complex -23.7189981105004d0 (- (/ pi 2))))
        (%ac-close (asinh (complex 0d0 1d10)) (complex 23.7189981105004d0 (/ pi 2)))
        (%ac-close (asinh (complex 0d0 -1d300)) (complex -691.4686750787736d0 (- (/ pi 2))))
        (%ac-close (asinh (complex -1d10 0d0)) (complex -23.7189981105004d0 0d0))
        (%ac-close (asinh (complex -1d10 1d0)) (complex -23.7189981105004d0 1d-10))
        (%ac-close (asinh (complex 0d0 -2.5d0)) (complex (- 1.5667992369724109d0) (- (/ pi 2)))))
  (t t t t t t))

(deftest asinh-large.zero-sign-of-the-real-part-does-not-pick-the-cut
  (list (%ac-close (asinh (complex -0d0 -1d10)) (asinh (complex 0d0 -1d10)))
        (%ac-close (asinh (complex -0d0 1d10)) (asinh (complex 0d0 1d10))))
  (t t))

(deftest asinh-small.exact
  (list (realpart (asinh (complex 1d-10 1d-10)))
        (realpart (asinh (complex -1d-10 0d0)))
        (%ac-close (asinh (complex 0.5d0 0.5d0)) #c(0.5306375309525179d0 0.4522784471511907d0)))
  (1d-10 -1d-10 t))

(deftest asin-acos-large.no-nan-no-infinity
  (list (%ac-close (asin (complex 0d0 1d10)) (complex 0d0 23.7189981105004d0))
        (%ac-close (asin (complex 1d0 1d10)) (complex 1d-10 23.7189981105004d0))
        (%ac-close (asin (complex 1d10 0d0)) (complex (/ pi 2) -23.7189981105004d0))
        (%ac-close (asin (complex -1d10 0d0)) (complex (- (/ pi 2)) 23.7189981105004d0))
        (%ac-close (acos (complex 1d10 0d0)) (complex 0d0 23.7189981105004d0))
        (%ac-close (acos (complex 0d0 1d10)) (complex (/ pi 2) -23.7189981105004d0)))
  (t t t t t t))

(deftest asin-acos.real-axis-cuts-by-quadrant-not-by-the-zero
  (list (%ac-close (asin (complex 2d0 -0d0)) (asin (complex 2d0 0d0)))
        (%ac-close (acos (complex -3d0 -0d0)) (acos (complex -3d0 0d0)))
        (%ac-close (asin (complex 2.5d0 0d0)) (complex (/ pi 2) -1.5667992369724109d0))
        (%ac-close (acos (complex -2d0 0d0)) (complex pi -1.3169578969248166d0)))
  (t t t t))

(deftest asin-acos-asinh.ordinary-values-unchanged
  (list (%ac-close (asin #c(0.5d0 0.5d0)) #c(0.4522784471511907d0 0.5306375309525179d0))
        (%ac-close (acos #c(0.5d0 0.5d0)) #c(1.118517879643706d0 -0.5306375309525179d0))
        (%ac-close (asinh #c(1d0 2d0)) #c(1.4693517443681852d0 1.0634400235777521d0))
        (%ac-close (asin #c(0d0 2d0)) #c(0d0 1.4436354751788103d0))
        (floatp (asin 0.5d0)) (floatp (asinh 2d0)))
  (t t t t t t))
