;;; DECODE-UNIVERSAL-TIME with an explicit zone over a grid of times and zones (day, month and year
;;; boundaries, leap days, negative and rational zones); the checksum is that of SBCL 2.6.8.

(defun %dutb-sum (zones uts)
  (let ((h 0))
    (dolist (z zones)
      (dolist (u uts)
        (dolist (v (multiple-value-list (decode-universal-time u z)))
          (setq h (mod (+ (* h 131)
                          (cond ((null v) 1) ((eq v t) 2)
                                ((integerp v) (+ 7 v))
                                ((rationalp v) (+ 11 (* 31 (numerator v)) (denominator v)))
                                (t 3)))
                       1000000007)))))
    h))

(deftest decode-universal-time-boundaries.grid-checksum
  (%dutb-sum '(0 1 -1 5 -5 12 -12 23 -23 24 -24 1/2 -1/2 11/2 -11/2 19/4 1/3 -1/3 7/3)
             '(0 1 59 60 3599 3600 86399 86400 5097599 5097600 2208988799 2208988800 3160771200 3194668800
               3900000000 4000000000 4417977600 6316531200 9467107200 100000000000 255000000000))
  904666138)

(deftest decode-universal-time-boundaries.bad-arguments
  (flet ((kind (thunk) (handler-case (progn (funcall thunk) :ok) (type-error () :type-error) (error () :error))))
    (list (kind (lambda () (decode-universal-time 0 25)))
          (kind (lambda () (decode-universal-time 0 -25)))
          (kind (lambda () (decode-universal-time 0 'a)))
          (kind (lambda () (decode-universal-time 0 "x")))
          (kind (lambda () (decode-universal-time 'a 0)))
          (kind (lambda () (decode-universal-time 1.5 0)))
          (kind (lambda () (decode-universal-time -1 0)))
          (kind (lambda () (decode-universal-time 0 nil)))))
  (:type-error :type-error :type-error :type-error :type-error :type-error :type-error :ok))
