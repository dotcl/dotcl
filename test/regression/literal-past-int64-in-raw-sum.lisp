;;; A sum of an integer literal past int64 and a small one, with + not inlined so that the compiler does not fold
;;; it, was lowered as raw int64 operands and stopped the assembler ("Expected integer, got 9223372036854775815")
;;; when its result fitted int64. The literal now enters the raw sum by its low 64 bits, which are all a wrapped
;;; sum needs, and the result is the exact one.

(deftest-emitting-only literal-past-int64-in-raw-sum.value
  (list (funcall (compile nil '(lambda (a) (declare (ignorable a) (notinline +))
                                (let ((xv (+ 9223372036854775815 -45))) (if (zerop xv) 1 xv))))
                 1)
        (funcall (compile nil '(lambda (a) (declare (ignorable a) (notinline +))
                                (values (ldb (byte 8 0) (let ((xv (+ 9223372036854775815 -4544871826018053)))
                                                          (if (zerop xv) 1 xv))))))
                 1)
        (funcall (compile nil '(lambda (a) (declare (ignorable a) (notinline - +))
                                (let ((xv (- -9223372036854775815 -45))) (if (zerop xv) 1 xv))))
                 1))
  (9223372036854775770 2 -9223372036854775770))
