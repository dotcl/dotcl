;;; PARSE-INTEGER and the one-argument FLOOR / TRUNCATE / CEILING / ROUND are
;;; entered straight from the call site and return their two values through the
;;; values channel. A caller that wants one value must see only the first, and
;;; the second value must not leak into the next form, an argument list, or a
;;; variable.

(defun %dcsv-parse (s) (+ 1 (parse-integer s)))
(defun %dcsv-floor (x) (let ((v (floor x))) v))
(defun %dcsv-round-list (x) (list (round x) (round x)))
(defun %dcsv-mixed (s x) (list (parse-integer s) (floor x) (ceiling x) (truncate x) (round x)))
(defun %dcsv-nested (s) (list (+ (parse-integer s) (parse-integer s)) (* 2 (floor 3.5d0))))
(defun %dcsv-cond (s x) (if (> (parse-integer s) 3) (floor x) (round x)))
(defun %dcsv-progn (s x) (progn (parse-integer s) (floor x)) (list (parse-integer s)))
(defun %dcsv-apply (s) (apply #'+ (list (parse-integer s) 1)))

(deftest direct-call-single-value.parse-integer
  (list (%dcsv-parse "5")
        (+ 1 (parse-integer "5"))
        (list (parse-integer "12"))
        (list (parse-integer "12") 3)
        (let ((x (parse-integer "7"))) x)
        (%dcsv-apply "9"))
  (6 6 (12) (12 3) 7 10))

(deftest direct-call-single-value.floor-family
  (list (%dcsv-floor 3.5) (%dcsv-floor -3.5d0) (%dcsv-floor 7/2)
        (%dcsv-round-list 2.5) (%dcsv-round-list 3.5d0) (%dcsv-round-list -2.5)
        (let ((x (floor 3.5))) x)
        (list (round 2.5))
        (list (truncate 9.9) (ceiling 9.1d0)))
  (3 -4 3 (2 2) (4 4) (-2 -2) 3 (2) (9 10)))

(deftest direct-call-single-value.mixed-and-nested
  (list (%dcsv-mixed "5" 2.5)
        (%dcsv-nested "4")
        (%dcsv-cond "9" 2.5)
        (%dcsv-cond "1" 2.5)
        (%dcsv-progn "6" 8.5))
  ((5 2 3 2 2) (8 6) 2 2 (6)))

;;; The second value is still there for a caller that asks for it.
(deftest direct-call-single-value.second-value-kept
  (list (multiple-value-list (parse-integer "5"))
        (multiple-value-list (floor 3.5))
        (multiple-value-list (round 2.5))
        (multiple-value-list (ceiling 3.5d0))
        (multiple-value-list (truncate -3.5)))
  ((5 1) (3 0.5) (2 0.5) (4 -0.5d0) (-3 -0.5)))
