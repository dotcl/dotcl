;;; A single-float literal with a decimal point is rounded once, from the exact decimal value:
;;; a decimal just above the midpoint of two singles reads as the upper one. (Parsed through a
;;; double, it first landed on the midpoint and then rounded to even, the wrong way.)

(deftest read-single-float.above-the-midpoint
  (list (read-from-string "1.000000059604644775390626")
        (read-from-string "1.00000005960464477539062500001")
        (read-from-string "1.000000059604644775390626e0")
        (read-from-string "1.000000059604644775390626f0"))
  (1.0000001 1.0000001 1.0000001 1.0000001))

;;; The midpoint itself, below it, ordinary literals, and doubles are unchanged.
(deftest read-single-float.neighbours
  (list (read-from-string "1.000000059604644775390625")
        (read-from-string "1.00000005960464477539062")
        (read-from-string "1.5")
        (read-from-string "-0.1")
        (read-from-string ".5")
        (read-from-string "0.1")
        (read-from-string "16777217.0")
        (read-from-string "16777217.000001")
        (read-from-string "1.0")
        (read-from-string "3.14159265358979")
        (read-from-string "1.000000059604644775390626d0")
        (let ((*read-default-float-format* 'double-float)) (read-from-string "1.000000059604644775390626")))
  (1.0 1.0 1.5 -0.1 0.5 0.1 1.6777216e7 1.6777218e7 1.0 3.1415927 1.0000000596046448d0 1.0000000596046448d0))

;;; The ends of the range, as SBCL reads them: a decimal that is too big is a reader error, the
;;; largest single and the denormals are read, and one too small to be a denormal reads as zero.
(deftest read-single-float.range
  (list (handler-case (read-from-string "1000000000000000000000000000000000000000.0")
          (reader-error () :reader-error))
        (handler-case (read-from-string "1.0e39") (reader-error () :reader-error))
        (handler-case (read-from-string "3.4028236e38") (reader-error () :reader-error))
        (read-from-string "3.4028235e38")
        (read-from-string "3.4028235677973366e38")
        (< 0.0 (read-from-string "1.0e-40") 1.0e-39)
        (< 0.0 (read-from-string "1.4e-45") 1.0e-44)
        (read-from-string "1.0e-46")
        (read-from-string "0.00000000000000000000000000000000000000000000000001")
        (read-from-string "1.0d-330")
        (< 0.0d0 (read-from-string "1.0d-320") 1.0d-319))
  (:reader-error :reader-error :reader-error 3.4028235e38 3.4028235e38 t t 0.0 0.0 0.0d0 t))
