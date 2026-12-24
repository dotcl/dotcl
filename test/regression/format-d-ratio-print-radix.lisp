;;; ~D ~B ~O ~X of a non-integer print it as ~A in that base without the radix prefix, whatever
;;; *PRINT-RADIX* is (an integer never got the prefix); the variable is restored afterwards.

(defun %fdr-forms (ratio)
  (let ((*print-radix* t))
    (list (format nil "~D" ratio) (format nil "~B" ratio) (format nil "~O" ratio) (format nil "~X" ratio)
          (with-output-to-string (s) (format s "~D" ratio))
          (with-output-to-string (s) (format s "~B" ratio))
          (format nil "x~Dy" ratio)
          (format nil "~D ~A" ratio ratio))))

(deftest format-d-ratio-print-radix.ratio
  (%fdr-forms 1/2)
  ("1/2" "1/10" "1/2" "1/2" "1/2" "1/10" "x1/2y" "1/2 #10r1/2"))

(deftest format-d-ratio-print-radix.float-and-integer
  (let ((*print-radix* t))
    (list (format nil "~D" 1.5) (format nil "~D" 255) (format nil "~X" 255) (format nil "~D" "a")
          (format nil "~A" 1/2) *print-radix*))
  ("1.5" "255" "FF" "a" "#10r1/2" t))

(deftest format-d-ratio-print-radix.default-radix
  (list (format nil "~D" 1/2) (format nil "~B" 5/2) (format nil "~X" 5/16) *print-radix*)
  ("1/2" "101/10" "5/10" nil))
