;; A LET-bound lambda whose body holds a macro that expands into a circular literal: the scan for uses of the variable
;; used to walk the circular constant for ever.
(defmacro %llc-circ (n)
  (let ((l (list n (+ n 1) (+ n 2))))
    (setf (cdr (last l)) l)
    `',l))

(deftest-emitting-only let-lambda-circular-literal
  (list (funcall (compile nil '(lambda (b) (let ((xf (lambda (xa) (+ xa b)))) (funcall xf 1) (car (%llc-circ 7))))) 5)
        (funcall (compile nil '(lambda (b) (let ((xf (lambda (xa) (+ xa b)))) (funcall xf (nth 4 (%llc-circ 7)))))) 5)
        (funcall (compile nil '(lambda (b) (let ((xf (lambda (xa) (+ xa b))) (l (quote (xf)))) (list (funcall xf 1) l)))) 5))
  (7 13 (6 (xf))))
