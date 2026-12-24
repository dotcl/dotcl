;;; The imaginary part of a real float is a float zero of the same format, also for an infinity or a NaN (where (* 0 x) is a NaN).

(deftest imagpart-nonfinite.zero-of-the-format
  (let* ((inf dotcl:double-float-positive-infinity) (ninf dotcl:double-float-negative-infinity)
         (sinf dotcl:single-float-positive-infinity) (nan (- inf inf)))
    (list (imagpart inf) (imagpart ninf) (imagpart sinf) (imagpart (- sinf)) (imagpart nan)
          (imagpart 1.5d0) (imagpart 2.5f0) (imagpart 7) (imagpart 1/2)))
  (0.0d0 0.0d0 0.0 0.0 0.0d0 0.0d0 0.0 0 0))
