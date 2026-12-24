;;; A local function whose parameter is declared DOUBLE-FLOAT and whose one body form is a double
;;; is substituted at its call inside a double-float expression: the value is not boxed.

(defun %fdcu-bytes (thunk)
  (funcall thunk)
  (min-allocated-bytes-logged thunk 3))

(defun %fdcu-run (n)
  (declare (fixnum n))
  (let ((s 0d0))
    (declare (double-float s))
    (flet ((st (x) (declare (double-float x)) (* x 1.0000001d0)))
      (dotimes (i n) (setq s (+ 1d0 (st s)))))
    s))

(deftest flet-double-call-unboxed.value
  (< (abs (- (%fdcu-run 10) 10.000004d0)) 1d-3)
  t)

(deftest-compiled-only flet-double-call-unboxed.no-box
  (< (%fdcu-bytes (lambda () (%fdcu-run 100000))) 100000)
  t)
