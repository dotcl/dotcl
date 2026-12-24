;;; LOOP REPEAT counts with a fixnum counter: no allocation per iteration (the counter was a boxed
;;; REAL, and every decrement of a count above the small-integer cache allocated a Fixnum), and
;;; the number of iterations is what counting the form down by 1 until it is negative gives.

(defun %lrc-count (x)
  (handler-case (loop repeat x count t) (error (e) (type-of e))))

(defun %lrc-early (x)
  (handler-case (let ((n 0))
                  (loop repeat x do (incf n) (when (> n 5) (return :more)) finally (return n)))
    (error (e) (type-of e))))

(deftest loop-repeat-count.iterations
  (mapcar #'%lrc-count (list 0 1 5 -3 2.5 0.5 3/2 7/2 1d0 -1.5 'a nil "x" (- (expt 2 70))))
  (0 1 5 0 2 0 1 3 1 0 type-error type-error type-error 0))

(deftest loop-repeat-count.huge-counts-are-not-finished
  (mapcar #'%lrc-early (list (expt 2 70) 1d300 5 6 7))
  (:more :more 5 :more :more))

(defun %lrc-run (n)
  (declare (fixnum n))
  (loop repeat n count t))

(deftest-compiled-only loop-repeat-count.no-allocation-per-iteration
  (progn
    (%lrc-run 10)
    (let* ((n nil)
           (bytes (min-allocated-bytes-logged (lambda () (setq n (%lrc-run 1000000))))))
      (list n (< bytes 100000))))
  (1000000 t))
