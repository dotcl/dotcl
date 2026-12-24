;;; (1+ x) and (1- x) of an operand that is already a raw int64 (a FIXNUM-declared
;;; parameter) take the promoting fixnum add / subtract, as (+ x 1) and (- x 1) do,
;;; instead of boxing x for the generic increment to take apart again.

(setf dotcl:*save-sil* t)

(defun %fir-inc (x) (declare (fixnum x)) (1+ x))
(defun %fir-dec (x) (declare (fixnum x)) (1- x))
(defun %fir-box (x) (declare (fixnum x)) (list (1+ x) (1- x)))

(defun %fir-sil-has (fn text) (and (search text (%fir-flat (dotcl:function-sil fn))) t))
(defun %fir-flat (x)
  (with-output-to-string (s) (let ((*print-pretty* nil) (*print-circle* nil)) (prin1 x s))))

(deftest fixnum-incdec-raw-operand.values
  (list (%fir-inc 0) (%fir-inc -1) (%fir-inc most-positive-fixnum) (%fir-inc 4611686018427387903)
        (%fir-dec 0) (%fir-dec 1) (%fir-dec most-negative-fixnum) (%fir-dec -4611686018427387904)
        (%fir-box 5) (%fir-box most-positive-fixnum)
        (mapcar #'%fir-inc '(1 2 3)) (funcall #'%fir-dec 10))
  (1 0 9223372036854775808 4611686018427387904
   -1 0 -9223372036854775809 -4611686018427387905
   (6 4) (9223372036854775808 9223372036854775806)
   (2 3 4) 9))

(deftest-compiled-only fixnum-incdec-raw-operand.sil
  (list (%fir-sil-has #'%fir-inc "AddFixnum")
        (%fir-sil-has #'%fir-inc "Runtime.Increment")
        (%fir-sil-has #'%fir-dec "SubtractFixnum")
        (%fir-sil-has #'%fir-dec "Runtime.Decrement")
        (%fir-sil-has #'%fir-box "Runtime.Increment"))
  (t nil t nil nil))

(setf dotcl:*save-sil* nil)
