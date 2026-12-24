;;; (SHIFTF I (1+ I)) on a FIXNUM variable, used as an index, reads the old value raw: the step closure of a
;;; string reader (com.inuoe.jzon's, jonathan's) made a Fixnum for it every character past 262143.

(defun %sci-make-step (in start end)
  (declare (type simple-string in) (type (integer 0 (#.array-dimension-limit)) start end))
  (let ((i start))
    (declare (type (integer 0 #.array-dimension-limit) i))
    (values (lambda () (when (< i end) (char in (shiftf i (1+ i)))))
            (lambda () i))))

(defun %sci-run (step n)
  (declare (type function step) (type fixnum n))
  (let ((c 0)) (declare (type fixnum c))
    (dotimes (k n) (when (funcall step) (incf c)))
    c))

(deftest shiftf-counter-index.values
  (let ((s (make-string 2000 :initial-element #\a)))
    (setf (char s 5) #\b)
    (multiple-value-bind (step pos) (%sci-make-step s 3 8)
      (list (funcall step) (funcall step) (funcall step) (funcall pos)
            (funcall step) (funcall step) (funcall step) (funcall pos))))
  (#\a #\a #\b 6 #\a #\a nil 8))

(deftest shiftf-counter-index.plain-variables
  (list (let ((i 5)) (declare (type fixnum i)) (list (shiftf i (+ i 2)) i))
        (let ((i 0)) (list (shiftf i 3) i))
        (let ((v (vector 10 20 30)) (i 0)) (declare (type fixnum i))
          (list (aref v (shiftf i (1+ i))) (aref v (shiftf i (1+ i))) i))
        (let ((i 5)) (declare (type fixnum i)) (multiple-value-list (shiftf i (1+ i)))))
  ((5 7) (0 3) (10 20 2) (5)))

(deftest-compiled-only shiftf-counter-index.no-boxing-past-the-small-integer-cache
  (let ((s (make-string 1000000 :initial-element #\a)))
    (multiple-value-bind (step) (%sci-make-step s 300000 1000000)
      (%sci-run step 1000)
      (let ((got (/ (min-allocated-bytes (lambda () (%sci-run step 100000)) 5) 100000.0)))
        ;; before: 24 bytes a step (a Fixnum above 262143)
        (if (<= got 4) :ok got))))
  :ok)
