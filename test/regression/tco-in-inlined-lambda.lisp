;;; A self tail call from inside an immediate lambda ((lambda (x) ...) arg) whose parameter has a
;;; declared type. The lambda is compiled as a LET; its parameter checks are not a function entry,
;;; so the call must loop back to the start of the function (its prologue runs again), not to a
;;; point inside the lambda. The prologue here counts its runs.

(defstruct (tcil-box (:constructor make-tcil-box ())) (a 0))
(defvar *tcil-count* 0)

(defun %tcil-typed-lambda (s n)
  (incf *tcil-count*)
  (if (= n 0)
      *tcil-count*
      ((lambda (x) (declare (type tcil-box x)) (if (< n -2) :runaway (%tcil-typed-lambda x (1- n)))) s)))

(defun %tcil-typed-lambda-safety0 (s n)
  (incf *tcil-count*)
  (if (= n 0)
      *tcil-count*
      ((lambda (x) (declare (type tcil-box x) (optimize (speed 3) (safety 0)))
         (if (< n -2) :runaway (%tcil-typed-lambda-safety0 x (1- n)))) s)))

(defun %tcil-typed-lambda-two (s n)
  (incf *tcil-count*)
  (cond ((= n 0) *tcil-count*)
        ((evenp n) ((lambda (x y) (declare (type tcil-box x) (type fixnum y) (optimize (safety 0)))
                      (if (< y -2) :runaway (%tcil-typed-lambda-two x y))) s (1- n)))
        (t (%tcil-typed-lambda-two s (1- n)))))

(defun %tcil-run (f) (setq *tcil-count* 0) (funcall f (make-tcil-box) 5))

(deftest tco-in-inlined-lambda.typed
  (%tcil-run #'%tcil-typed-lambda)
  6)

(deftest tco-in-inlined-lambda.typed-safety-0
  (%tcil-run #'%tcil-typed-lambda-safety0)
  6)

(deftest tco-in-inlined-lambda.two-parameters-mixed-tail-calls
  (%tcil-run #'%tcil-typed-lambda-two)
  6)

(deftest tco-in-inlined-lambda.result-of-the-lambda
  (progn (setq *tcil-count* 0)
         (list (funcall #'%tcil-typed-lambda (make-tcil-box) 0) (%tcil-run #'%tcil-typed-lambda)))
  (1 6))

(defun %tcil-outer-check (s n)
  (declare (type tcil-box s) (type fixnum n))
  (incf *tcil-count*)
  (if (= n 0) *tcil-count* (%tcil-outer-check s (1- n))))

(deftest tco-in-inlined-lambda.function-entry-loop-unchanged
  (%tcil-run #'%tcil-outer-check)
  6)

(deftest tco-in-inlined-lambda.function-entry-still-checks-its-types
  (handler-case (progn (%tcil-outer-check 'not-a-box 1) :no-error)
    (type-error () :type-error))
  :type-error)
