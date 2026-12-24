;;; Inside the body of a counting loop the variable is below the limit: (1+ i), (+ i 1), (float (1+ i) 1d0)
;;; and (/ d (1+ i)) are fixnums there, and make no Fixnum, whatever fixnum the limit is. The value the last
;;; step leaves (the limit itself, or past it for a step of more than 1) is read only by the exit test.

(deftype %lb-vec () '(simple-array double-float (*)))

(defun %lb-bytes (thunk)
  (funcall thunk)
  (min-allocated-bytes-logged thunk 3))

(defun %lb-dotimes (n v) (declare (type fixnum n) (type %lb-vec v))
  (let ((s 0d0)) (dotimes (i n) (incf s (/ (aref v (mod i 1000)) (1+ i)))) s))
(defun %lb-do (n v) (declare (type fixnum n) (type %lb-vec v))
  (let ((s 0d0)) (do ((i 0 (1+ i))) ((>= i n) s) (incf s (/ (aref v (mod i 1000)) (+ i 1)))) s))
(defun %lb-loop (n v) (declare (type fixnum n) (type %lb-vec v))
  (let ((s 0d0)) (loop for i from 0 below n do (incf s (float (1+ i) 1d0))) s))
(defun %lb-upto (n) (declare (type fixnum n))
  (let ((s 0d0)) (loop for i from 0 to (1- n) do (incf s (float (1+ i) 1d0))) s))

(defvar *%lb-v* (let ((a (make-array 1000 :element-type 'double-float))) (dotimes (i 1000) (setf (aref a i) (+ 1d0 i))) a))

(deftest-compiled-only loop-body-counter.no-allocation
  (list (< (%lb-bytes (lambda () (%lb-dotimes 600000 *%lb-v*))) 50000)
        (< (%lb-bytes (lambda () (%lb-do 600000 *%lb-v*))) 50000)
        (< (%lb-bytes (lambda () (%lb-loop 600000 *%lb-v*))) 50000))
  (t t t))

(deftest loop-body-counter.values
  (list (%lb-dotimes 5000 *%lb-v*) (%lb-do 5000 *%lb-v*) (%lb-loop 3000 *%lb-v*) (%lb-upto 3000))
  (1740.9437419772858d0 1740.9437419772858d0 4501500.0d0 4501500.0d0))

;;; The limit near the top of the fixnums: a bounded number of passes, the sum past the fixnums is exact.
(defun %lb-top-below ()
  (let ((max (1- (expt 2 63))) (acc '()))
    (do ((i (- max 3) (1+ i))) ((>= i max)) (push (1+ i) acc))
    (nreverse acc)))
(defun %lb-top-to ()
  (let ((max (1- (expt 2 63))) (acc '()))
    (loop for i from (- max 2) to max do (push (+ i 1) acc))
    (nreverse acc)))
(defun %lb-top-down ()
  (let ((min (- (expt 2 63))) (acc '()))
    (loop for i from (+ min 2) downto min do (push (- i 1) acc))
    (nreverse acc)))
(defun %lb-top-step2 ()
  (let ((max (1- (expt 2 63))) (acc '()))
    (do ((i (- max 5) (+ i 2))) ((>= i max)) (push (+ i 3) acc))
    (nreverse acc)))

(deftest loop-body-counter.top-of-range
  (list (%lb-top-below) (%lb-top-to) (%lb-top-down) (%lb-top-step2))
  ((9223372036854775805 9223372036854775806 9223372036854775807)
   (9223372036854775806 9223372036854775807 9223372036854775808)
   (-9223372036854775807 -9223372036854775808 -9223372036854775809)
   (9223372036854775805 9223372036854775807 9223372036854775809)))

;;; The value the loop ends with, read after the last step: not cut.
(defun %lb-result (n) (declare (type fixnum n))
  (dotimes (i n (1+ i)) nil))
(defun %lb-result-top ()
  (let ((max (1- (expt 2 63))))
    (do ((i (- max 2) (1+ i))) ((>= i max) (+ i 1)))))

(deftest loop-body-counter.exit-value
  (list (%lb-result 5) (%lb-result 0) (%lb-result -3) (%lb-result-top))
  (6 1 1 9223372036854775808))

;;; Zero and negative limits, a double limit, a counter assigned in the body, a captured counter.
(defun %lb-zero (n) (declare (type fixnum n)) (let ((acc '())) (dotimes (i n) (push (1+ i) acc)) acc))
(defun %lb-double-limit () (let ((acc '())) (loop for i from 0 below 2.5d0 do (push (1+ i) acc)) (nreverse acc)))
(defun %lb-assigned (n) (declare (type fixnum n))
  (let ((acc '())) (dotimes (i n) (push (1+ i) acc) (when (= i 1) (setq i 5))) (nreverse acc)))
(defun %lb-captured (n) (declare (type fixnum n))
  (let ((fs '())) (dotimes (i n) (push (lambda () (1+ i)) fs)) (mapcar #'funcall (nreverse fs))))

(deftest loop-body-counter.odd-shapes
  (list (%lb-zero 0) (%lb-zero -2) (%lb-zero 3) (%lb-double-limit) (%lb-assigned 10) (%lb-captured 3))
  (nil nil (3 2 1) (1 2 3) (1 2 7 8 9 10) (4 4 4)))
