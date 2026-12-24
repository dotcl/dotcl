;;; (SBIT B (+ I 2)) / (BIT B (- I 1)) / (SBIT B (* I 2)) with a fixnum I: the subscript is computed with an overflow
;;; check and the bit read raw, in a test position too, with no Fixnum built for the sum. Out of range, negative and
;;; overflowing subscripts, and the plain forms, give the answers SBCL gives.

(defun %sbi-twin (bits n) (declare (fixnum n) (type (simple-bit-vector *) bits))
  (let ((count 0)) (declare (fixnum count))
    (loop for i from 3 to (- n 2) do (when (and (= 1 (sbit bits i)) (= 1 (sbit bits (+ i 2)))) (incf count 1000000)))
    count))
(defun %sbi-at (bits i) (declare (fixnum i)) (list (sbit bits (+ i 1)) (bit bits (- i 1)) (sbit bits (* i 2)) (bit bits (max 0 (- i 3)))))
(defun %sbi-plain (bits i) (list (sbit bits (+ i 1)) (bit bits (- i 1))))
(defun %sbi-err (thunk) (handler-case (funcall thunk) (type-error () :type-error) (error () :error)))

(deftest sbit-computed-index.values-and-errors
  (let ((b (make-array 130 :element-type 'bit :initial-element 0)) (mp most-positive-fixnum) (mn most-negative-fixnum))
    (loop for i from 0 below 130 by 3 do (setf (sbit b i) 1))
    (loop for i from 1 below 130 by 7 do (setf (sbit b i) 1))
    (list (%sbi-twin b 130) (%sbi-at b 10) (%sbi-at b 40) (%sbi-at b 64) (%sbi-at b 1) (%sbi-plain b 63)
          (%sbi-err (lambda () (%sbi-at b 130))) (%sbi-err (lambda () (%sbi-at b 64))) (%sbi-err (lambda () (%sbi-at b 0)))
          (%sbi-err (lambda () (%sbi-at b -5))) (%sbi-err (lambda () (%sbi-plain b 130))) (%sbi-err (lambda () (%sbi-plain b 0)))
          (%sbi-err (lambda () (%sbi-plain b mp))) (%sbi-err (lambda () (%sbi-plain b mn)))
          (%sbi-err (lambda () (%sbi-at b (floor mp 2)))) (%sbi-err (lambda () (%sbi-at b mp)))))
  (12000000 (0 1 0 0) (0 1 0 0) (0 1 0 0) (0 1 0 1) (1 0) :TYPE-ERROR (0 1 0 0) :TYPE-ERROR :TYPE-ERROR :TYPE-ERROR :TYPE-ERROR :TYPE-ERROR :TYPE-ERROR :TYPE-ERROR :TYPE-ERROR) )
