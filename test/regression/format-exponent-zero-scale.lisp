;;; Zero in ~E carries the scale factor's exponent and keeps a single leading zero.

(deftest format-exponent-zero-scale.digits-and-exponent
  (list (format nil "~10,2,3,2E" 0.0d0)
        (format nil "~10,3,2,2E" 0.0d0)
        (format nil "~10,2,3,0E" 0.0d0)
        (format nil "~10,2,3,-1E" 0.0d0)
        (format nil "~10,2,3,3E" 0.0d0)
        (format nil "~10,0,3,2E" -0.0d0)
        (format nil "~,,,2E" 0.0d0)
        (format nil "~,,,0E" 0.0d0)
        (format nil "~,,,-1E" 0.0d0))
  ("  0.0d-001"
   "  0.00d-01"
   " 0.00d+001"
   " 0.00d+002"
   "  0.0d-002"
   " -0.0d-001"
   "0.0d-1"
   "0.0d+1"
   "0.0d+2"))

(deftest format-exponent-zero-scale.narrow-width
  (list (format nil "~5,1,,2E" 0.0d0)
        (format nil "~5,1,,2,'*E" 0.0d0)
        (format nil "~4,1,,2,'*E" -0.0d0))
  (".0d-1" ".0d-1" "****"))
