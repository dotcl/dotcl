;;; A circular constant ('#1=(1 2 3 . #1#)) inside a body the compiler analyses before it compiles it: the
;;; analyses stop at a QUOTE (or visit each cons of its data once), so the form compiles instead of looping.
;;; Each function below hung the compiler in a different analysis (a LET of a raw array, a counting loop,
;;; a LET of the literal, a structure LET with a FORMAT, the iterated slot access of a loop).

(defstruct (clit-s (:constructor make-clit-s)) (a 0 :type fixnum) (b 0d0 :type double-float))

(defun %clit-raw-array ()
  (let ((xa (make-array 2 :element-type '(unsigned-byte 8))))
    (setf (aref xa 0) (logand 255 (nth 4 '#1=(1 2 3 . #1#))))
    (aref xa 0)))

(defun %clit-dotimes (a)
  (let ((s 0)) (dotimes (i 3) (incf s (+ i a (nth 4 '#2=(1 2 3 . #2#))))) s))

(defun %clit-let (a)
  (declare (ignorable a))
  (let ((x '#3=(1 2 3 . #3#))) (nth 4 x)))

(defun %clit-format (a)
  (with-output-to-string (s) (format s "~a" (+ a (nth 4 '#4=(1 2 3 . #4#))))))

(defun %clit-struct-loop (a)
  (let ((s (make-clit-s)))
    (dotimes (i 3) (incf (clit-s-a s) (+ a (nth 4 '#5=(1 2 3 . #5#)))))
    (loop for i below 2 do (setf (clit-s-b s) (+ (clit-s-b s) (float i 1d0))))
    (list (clit-s-a s) (clit-s-b s))))

(defun %clit-let* (a)
  (let* ((x (+ a 1)) (y (+ x (nth 4 '#6=(1 2 3 . #6#))))) (declare (fixnum x y)) y))

(defun %clit-double (a)
  (let ((d (float a 1d0))) (declare (double-float d))
    (dotimes (i 3) (setq d (+ d (float (nth 4 '#7=(1 2 3 . #7#)) 1d0))))
    d))

(deftest circular-literal-analyses.compiles-and-runs
  (list (%clit-raw-array) (%clit-dotimes 1) (%clit-let 0) (%clit-format 1)
        (%clit-struct-loop 1) (%clit-let* 1) (%clit-double 1))
  (2 12 2 "3" (9 1d0) 4 7d0))

(deftest circular-literal-analyses.literal-is-the-same-object
  (let ((l (let ((r '#8=(1 2 3 . #8#))) (list r (eq r (cdddr r))))))
    (list (eq (first l) (fourth (first l))) (second l)))
  (nil t))
