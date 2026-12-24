;;; A comparison of two (unsigned-byte 64) words whose operand has a loop in it: (> 5 (LOGAND 63 (DOTIMES ...))).
;;; The first operand was pushed on the CIL stack and the loop's exit (LEAVE) emptied it: "Common Language
;;; Runtime detected an invalid program". An operand with a branch, a label or a LEAVE goes through a temp first.

(defun %uwc-when (b)
  (declare (type (integer -1000 -1) b))
  (when (> 5 (logand 63 (dotimes (i 3 7) b))) :yes))

(defun %uwc-if (b)
  (declare (type (integer -1000 -1) b))
  (if (< (logand 63 (dotimes (i 3 7) b)) 9) :small :big))

(defun %uwc-value (b x)
  (declare (type (integer -1000 -1) b) (type (unsigned-byte 64) x))
  (list (> x (logand 63 (dotimes (i 3 7) b)))
        (<= (logand 15 (dotimes (i 3 7) b)) (logand x 255))
        (= (logand 63 (dotimes (i 2 7) b)) (logand 63 (dotimes (i 3 7) b)))))

(defun %uwc-both (b)
  (declare (type (integer -1000 -1) b))
  (when (>= (logand 63 (dotimes (i 3 b) 5)) (logand 63 (dotimes (i 3 9) b))) :ge))

(deftest %uwc-values
  (list (%uwc-when -3) (%uwc-if -3) (%uwc-value -3 18446744073709551615) (%uwc-value -3 0) (%uwc-both -3))
  (nil :small (t t t) (nil nil t) :ge))
