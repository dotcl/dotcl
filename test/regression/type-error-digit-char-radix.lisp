;;; DIGIT-CHAR with a radix outside 2..36 is a type-error naming (INTEGER 2 36), as SBCL does.

(defmacro %ted (form)
  `(handler-case ,form
     (type-error (e) (list (type-error-datum e) (type-error-expected-type e)))
     (error (e) (list :other (type-of e)))))

(deftest type-error-digit-char-radix.out-of-range
  (list (%ted (digit-char 5 1)) (%ted (digit-char 5 37)) (%ted (digit-char 5 -1)) (%ted (digit-char 5 100)))
  ((1 (integer 2 36)) (37 (integer 2 36)) (-1 (integer 2 36)) (100 (integer 2 36))))

(deftest type-error-digit-char-radix.not-an-integer
  (list (%ted (digit-char 5 'a)) (%ted (digit-char 5 1.5)))
  ((a (integer 2 36)) (1.5 (integer 2 36))))

(deftest type-error-digit-char-radix.still-works
  (list (digit-char 5) (digit-char 11 16) (digit-char 5 5) (digit-char 35 36))
  (#\5 #\B nil #\Z))
