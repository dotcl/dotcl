;;; A radix directive with a non-integer argument prints it as ~A, so a bad V
;;; parameter value is not used and must not be rejected (CLHS 22.3.2.2).

(defun %fvnr-error-datum (control &rest args)
  (handler-case (progn (apply #'format nil control args) :no-error)
    (type-error (e) (type-error-datum e))))

(deftest format-v-noninteger-radix.all-radixes
  (list (format nil "~vD" "x" 5/2) (format nil "~vB" "x" 5/2)
        (format nil "~vO" "x" 5/2) (format nil "~vX" "x" 5/2)
        (format nil "~v,'0D" 'bad 1/3) (format nil "~vD" "x" "str")
        (format nil "~vD" "x" 1.5))
  ("5/2" "101/10" "5/2" "5/2" "1/3" "str" "1.5"))

(deftest format-v-noninteger-radix.runtime-control
  (let ((control "~vD"))
    (list (format nil control "x" 5/2) (format nil control "y" "str")))
  ("5/2" "str"))

(deftest format-v-noninteger-radix.integer-argument-still-checks
  (list (%fvnr-error-datum "~vD" "x" 5)
        (%fvnr-error-datum "~vB" "x" 5))
  ("x" "x"))

(deftest format-v-noninteger-radix.valid-parameters
  (list (format nil "~vD" 8 5) (format nil "~v,'0D" 8 5)
        (format nil "~vB" 8 5) (format nil "~vX" 4 255))
  ("       5" "00000005" "     101" "  FF"))
