;;; MAP into a string whose function returns a non-character: the type-error names CHARACTER.

(defmacro %tems (form)
  `(handler-case ,form
     (type-error (e) (list (type-error-datum e) (type-error-expected-type e)))
     (error (e) (list :other (type-of e)))))

(deftest type-error-map-string.non-character
  (list (%tems (map 'string #'identity (list 1))) (%tems (map 'string #'identity (vector 2)))
        (%tems (map 'string (lambda (x) (* x 2)) (list 3 4))))
  ((1 character) (2 character) (6 character)))

(deftest type-error-map-string.still-works
  (list (map 'string #'char-upcase "abc") (map 'string (lambda (x) (code-char (+ 65 x))) (list 0 1)))
  ("ABC" "AB"))
