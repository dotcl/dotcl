;;; A special declaration in the body of a LET does not reach the init forms: a LET-bound lambda still
;;; reads the lexical binding.

(deftest let-lambda-special-declaration.body
  (let ((y :lex))
    (progv '(y) '(1)
      (let ((f (lambda () y)))
        (declare (special y))
        (funcall f))))
  :lex)

(deftest let-lambda-special-declaration.other-name
  (let ((y :lex))
    (progv '(yy) '(1)
      (let ((f (lambda () y)))
        (declare (special y))
        (handler-case (funcall f) (unbound-variable () :unbound)))))
  :lex)

(deftest let-lambda-special-declaration.without-declaration
  (let ((y :lex))
    (let ((f (lambda () y)))
      (funcall f)))
  :lex)

;; a symbol macro or a macro in the lambda reads the binding where the lambda is written
(deftest let-lambda-special-declaration.symbol-macro-in-lambda
  (symbol-macrolet ((s z))
    (let ((z 1))
      (let ((f (lambda () s)))
        (let ((z 2))
          (list z (funcall f))))))
  (2 1))

(deftest let-lambda-special-declaration.macro-in-lambda
  (let ((z 1))
    (macrolet ((m () 'z))
      (let ((f (lambda () (m))))
        (let ((z 2))
          (list z (funcall f))))))
  (2 1))
