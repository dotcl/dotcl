;;; COMPLEX takes reals: a complex argument is a type-error, not a complex with a complex part
;;; ((complex 1 #c(1 2)) used to give #C(1 #C(1 2)), whose REALPART is 1 and which is of type COMPLEX).

(defun %cpr-type-error-p (thunk)
  (handler-case (progn (funcall thunk) nil)
    (type-error (e) (and (typep (type-error-datum e) 'complex) t))))

(deftest complex-parts-are-reals.complex-argument
  (list (%cpr-type-error-p (lambda () (complex #c(1 2))))
        (%cpr-type-error-p (lambda () (complex 1 #c(1 2))))
        (%cpr-type-error-p (lambda () (complex #c(1 2) 3)))
        (%cpr-type-error-p (lambda () (funcall 'complex #c(1.5 2.5) 1)))
        (%cpr-type-error-p (lambda () (apply #'complex (list 1 #c(0 1))))))
  (t t t t t))

;;; Reals still make complexes (a rational complex with a zero imaginary part is the real).
(deftest complex-parts-are-reals.reals
  (list (complex 1 2) (complex 1.5 2) (complex 1) (complex 1/2 0) (complex 1.0 0) (complex 0 0.0)
        (complex 3 -4.5d0) (complexp (complex 1 2)) (complexp (complex 1 0)))
  (#c(1 2) #c(1.5 2.0) 1 1/2 #c(1.0 0.0) #c(0.0 0.0) #c(3.0d0 -4.5d0) t nil))
