;;; POSITION / FIND on a LET variable bound to a literal string that is only ever searched: compiled as a search of the
;;; literal. Any other use of the variable (assignment, a function call on it, a closure) leaves the call alone.
;;; The expected answers are those of SBCL.

(defun %plx-f1 (c) (let ((s "ACGT")) (position c s)))
(defun %plx-f2 (c) (let ((s "ACGT")) (declare (simple-string s)) (list (position c s) (find c s) (position c s :test #'char=) (position c s :start 2) (position c s :from-end t))))
(defun %plx-f3 (c) (let ((s "ACGTA")) (position c s :from-end t)))
(defun %plx-f4 (c) (let ((s "ACGT")) (setq s "TTTT") (position c s)))
(defun %plx-f5 (c) (let ((s (copy-seq "ACGT"))) (setf (char s 0) #\T) (position c s)))
(defun %plx-f6 (c) (let ((s "ACGT")) (list (position c s) (let ((s "TGCA")) (position c s)) (position c s))))
(defun %plx-f7 (c) (let ((s "ACGT")) (funcall (lambda () (position c s)))))
(defun %plx-f8 (c) (let ((s "ACGT")) (list (position c s) (length s))))
(defun %plx-f9 (c d) (let ((s "ACGT")) (list (position c s) (position d s) (find d s))))
(defun %plx-f10 (c) (let* ((s "ACGT") (n (position c s))) (list n (position #\T s))))
(defun %plx-f11 (x) (let ((s "ACGT")) (position x s)))
(defun %plx-f12 (c) (let ((s "AcGt")) (list (position c s :test #'char-equal) (position c s :test #'eql) (find c s :test #'char=))))
(defun %plx-f13 (c) (let ((s "ACGT")) (declare (ignorable s)) (let ((s (reverse "ACGT"))) (position c s))))
(defun %plx-f14 (c) (let ((s "ACGT")) (position c s :key #'char-upcase)))
(defun %plx-run (f &rest args) (handler-case (apply f args) (error (e) (type-of e))))

(deftest position-let-literal-string.searches
  (list (mapcar (lambda (c) (%plx-run '%plx-f1 c)) '(#\A #\T #\Z))
        (%plx-run '%plx-f2 #\G) (%plx-run '%plx-f3 #\A) (%plx-run '%plx-f4 #\T) (%plx-run '%plx-f5 #\T)
        (%plx-run '%plx-f6 #\T) (%plx-run '%plx-f7 #\G) (%plx-run '%plx-f8 #\C) (%plx-run '%plx-f9 #\C #\T)
        (%plx-run '%plx-f10 #\G) (%plx-run '%plx-f11 5) (%plx-run '%plx-f11 nil) (%plx-run '%plx-f12 #\g)
        (%plx-run '%plx-f13 #\A) (%plx-run '%plx-f14 #\a))
  ((0 3 nil) (2 #\G 2 2 2) 4 0 0 (3 0 3) 2 (1 4) (1 3 #\T) (2 3) nil nil (2 nil nil) 3 nil))
