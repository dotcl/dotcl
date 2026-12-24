;;; ACOSH of a complex number with an imaginary part of -0.0 takes the lower side of the branch cut
;;; (the conjugate of the upper-side value, as SBCL does), and keeps the exact real part near the
;;; unit circle; the +0.0 side and the other inputs are unchanged.

(defun %acz-sign (x) (if (minusp (float-sign x)) :neg :pos))
(defun %acz (re im) (acosh (complex re im)))

(deftest acosh-negzero.imag-sign-lower-side
  (list (%acz-sign (imagpart (%acz -1d0 -0.0d0)))
        (%acz-sign (imagpart (%acz 1d0 -0.0d0)))
        (%acz-sign (imagpart (%acz 2d0 -0.0d0)))
        (%acz-sign (imagpart (%acz -2d0 -0.0d0)))
        (%acz-sign (imagpart (%acz 0.5d0 -0.0d0)))
        (%acz-sign (imagpart (%acz 0d0 -0.0d0))))
  (:neg :neg :neg :neg :neg :neg))

(deftest acosh-negzero.upper-side-unchanged
  (list (%acz-sign (imagpart (%acz -1d0 0d0)))
        (%acz-sign (imagpart (%acz 2d0 0d0)))
        (%acz-sign (imagpart (%acz 0.5d0 0d0)))
        (< (abs (- (imagpart (%acz -1d0 0d0)) pi)) 1d-12))
  (:pos :pos :pos t))

(deftest acosh-negzero.conjugate-symmetry
  (flet ((close (a b) (and (< (abs (- (realpart a) (realpart b))) 1d-12) (< (abs (- (imagpart a) (imagpart b))) 1d-12))))
    (list (close (%acz -1d0 -0.0d0) (conjugate (%acz -1d0 0d0)))
          (close (%acz 0.5d0 -0.0d0) (conjugate (%acz 0.5d0 0d0)))
          (close (%acz -3d0 -0.0d0) (conjugate (%acz -3d0 0d0)))
          (close (%acz 1d10 -0.0d0) (conjugate (%acz 1d10 0d0)))))
  (t t t t))

(deftest acosh-negzero.no-roundoff-in-the-real-part
  (list (realpart (%acz 0.5d0 -0.0d0)) (realpart (%acz 0.5d0 0d0)) (realpart (%acz -0.5d0 -0.0d0)))
  (0d0 0d0 0d0))

(deftest acosh-negzero.other-inputs-unchanged
  (flet ((close (a b) (and (< (abs (- (realpart a) (realpart b))) 1d-12) (< (abs (- (imagpart a) (imagpart b))) 1d-12))))
    (list (close (acosh #c(1d0 2d0)) #c(1.5285709194809982d0 1.1437177404024204d0))
          (close (acosh #c(0d0 2d0)) #c(1.4436354751788103d0 1.5707963267948966d0))
          (close (acosh #c(0d0 -2d0)) #c(1.4436354751788103d0 -1.5707963267948966d0))
          (< (abs (- (acosh 2d0) 1.3169578969248166d0)) 1d-12)
          (floatp (acosh 2d0))))
  (t t t t t))
