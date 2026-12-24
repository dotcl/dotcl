;;; ~G of a single-float whose shortest form has eight digits keeps all eight in the fixed text
;;; (a listed deviation from SBCL, which drops the eighth digit for some values); ~F and PRIN1
;;; agree with it.

(deftest format-g-single-eight.fixed-text
  (list (format nil "~G" 6.5604883e8) (format nil "~G" 9.1946056e7) (format nil "~G" 1.2345678e8))
  ("656048830.    " "91946056.    " "123456780.    "))

(deftest format-g-single-eight.agrees-with-f-and-prin1
  (list (format nil "~F" 6.5604883e8) (prin1-to-string 6.5604883e8)
        (format nil "~F" 9.1946056e7) (prin1-to-string 9.1946056e7))
  ("656048830.0" "6.5604883e8" "91946056.0" "9.1946056e7"))

(deftest format-g-single-eight.unaffected-neighbours
  (list (format nil "~G" 12345679.0) (format nil "~G" 5.555556e9))
  ("12345679.    " "5555556000.    "))
