;;; RATIONALIZE finds the simplest rational in a float's rounding interval with integer arithmetic over one common
;;; denominator, so no ratio is built and reduced at every step of the descent. The results are those of the
;;; ratio-based descent, and a call allocates a fraction of what it did.

(defun %rid-simplest (lo hi)
  (labels ((simplest (lo hi)
             (multiple-value-bind (fl rem) (floor lo)
               (cond ((zerop rem) fl)
                     ((< fl (floor hi)) (1+ fl))
                     (t (+ fl (/ (simplest (/ (- hi fl)) (/ (- lo fl))))))))))
    (simplest lo hi)))

(defun %rid-ref (x)
  (multiple-value-bind (m e s) (integer-decode-float x)
    (when (>= e 0) (return-from %rid-ref (rational x)))
    (let* ((ulp (/ 1 (ash 1 (- e))))
           (val (* m ulp)) (half (/ ulp 2))
           (min-e (nth-value 1 (integer-decode-float (if (typep x 'double-float) least-positive-double-float least-positive-single-float))))
           (lower (if (and (= m (ash 1 (1- (float-digits x)))) (> e min-e)) (/ half 2) half))
           (cand (%rid-simplest (- val lower) (+ val half))))
      (if (minusp s) (- cand) cand))))

(defun %rid-alloc () (dotnet:static "System.GC" "GetAllocatedBytesForCurrentThread"))

(deftest rationalize-integer-descent.known-values
  (list (rationalize 0.1d0) (rationalize 0.1f0) (rationalize 3.2d0) (rationalize -0.75d0) (rationalize 0.5d0)
        (rationalize 1d22) (rationalize 1d23) (rationalize 0d0) (rationalize 0.3333333333333333d0)
        (rationalize 3.141592653589793d0) (rationalize 123456789.123d0) (rationalize 0.3f0)
        (rationalize 5) (rationalize 3/7))
  (1/10 1/10 16/5 -3/4 1/2 10000000000000000000000 99999999999999991611392 0 1/3
   245850922/78256779 123456789123/1000 3/10 5 3/7))

(deftest rationalize-integer-descent.matches-reference
  (let ((bad 0) (seed 7))
    (flet ((next () (setq seed (mod (+ (* seed 6364136223846793005) 1442695040888963407) 18446744073709551616))))
      (dotimes (i 3000)
        (let* ((m (ldb (byte 52 0) (ash (next) -8))) (e (- (mod (ash (next) -20) 400) 200))
               (x (scale-float (+ 1d0 (/ m 4.5035996273704960d15)) e)))
          (unless (and (= (rationalize x) (%rid-ref x)) (= (rationalize (- x)) (- (%rid-ref x)))) (incf bad))))
      (dotimes (i 3000)
        (let* ((m (ldb (byte 23 0) (ash (next) -8))) (e (- (mod (ash (next) -20) 100) 50))
               (x (scale-float (+ 1f0 (/ m 8388608f0)) e)))
          (unless (= (rationalize x) (%rid-ref x)) (incf bad))))
      ;; powers of two (the narrower lower boundary), the smallest normals and the subnormals
      (loop for e from -1074 to -1 by 7
            do (let ((x (scale-float 1d0 e))) (unless (= (rationalize x) (%rid-ref x)) (incf bad))))
      (loop for k in '(1 2 3 5 1000 4503599627370495 4503599627370496)
            do (let ((x (scale-float (float k 1d0) -1074))) (when (plusp x) (unless (= (rationalize x) (%rid-ref x)) (incf bad)))))
      (loop for e from -149 to -1 by 3
            do (let ((x (scale-float 1f0 e))) (unless (= (rationalize x) (%rid-ref x)) (incf bad)))))
    bad)
  0)

(deftest rationalize-integer-descent.rounds-back
  (let ((bad 0))
    (dotimes (i 2000)
      (let ((x (/ (float (+ 1000003 (* i 7919)) 1d0) 3d0)))
        (unless (= (float (rationalize x) 1d0) x) (incf bad))))
    bad)
  0)

;; 2149 bytes per call with the ratio-based descent, 584 with integers.
(deftest-compiled-only rationalize-integer-descent.allocation
  (let ((xs (loop for i from 1 to 200 collect (/ (float (+ 1000003 (* i 7919)) 1d0) 3d0))))
    (dolist (x xs) (rationalize x))
    (< (/ (min-allocated-bytes-logged (lambda () (dolist (x xs) (rationalize x)))) 200.0) 1200))
  t)
