;;; An argument of a call of an inline local function is evaluated where the call is written: a
;;; RETURN in it leaves the block there, also when the body has to see an outer block of that name.

(deftest flet-inline-argument-return.argument
  (block nil
    (flet ((f (x) (when (< x 0) (return :neg)) (1+ x)))
      (declare (inline f))
      (list (loop (f (return 5))) :after)))
  (5 :after))

(deftest flet-inline-argument-return.body-still-outer
  (block nil
    (flet ((f (x) (when (< x 0) (return :neg)) (1+ x)))
      (declare (inline f))
      (loop (f -1) (return :inner))
      :after))
  :neg)

(deftest flet-inline-argument-return.return-from
  (block b
    (flet ((f (x) (when (< x 0) (return-from b :neg)) (1+ x)))
      (declare (inline f))
      (list (block b (f (return-from b 5))) (f 1))))
  (5 2))

(deftest flet-inline-argument-return.labels-rest
  (block nil
    (labels ((f (x &rest r) (when (< x 0) (return :neg)) (cons x r)))
      (declare (inline f))
      (list (loop (f 1 (return 5))) (loop (return (f 2 3))))))
  (5 (2 3)))

(deftest flet-inline-argument-return.macro-argument
  (block nil
    (flet ((f (x) (when (< x 0) (return :neg)) (1+ x)))
      (declare (inline f))
      (macrolet ((leave () '(return 5)))
        (list (loop (f (leave))) :after))))
  (5 :after))

(deftest flet-inline-argument-return.go
  (let ((n 0))
    (tagbody
       (flet ((f (x) (when (< x 0) (go out)) (1+ x)))
         (declare (inline f))
         (tagbody
            (f (progn (incf n) (go skip)))
          skip))
     out)
    n)
  1)
