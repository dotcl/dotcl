;;; CHECK-TYPE of a constant (a number, a string, a keyword, a quoted form) has no place to store a corrected
;;; value into. It signals the plain TYPE-ERROR "The value 5 is not of type STRING" instead of expanding into
;;; a SETF of the constant (which printed the internal %CHECK-TYPE-STORE helper). A place keeps its
;;; STORE-VALUE restart and its "The value of X is 5, which is not of type STRING." message.

(defun cct-message (thunk)
  (handler-case (progn (funcall thunk) :no-error)
    (type-error (e) (list (princ-to-string e) (type-error-datum e) (type-error-expected-type e)))))

(deftest check-type-constant-place.number
  (cct-message (lambda () (eval '(check-type 5 string))))
  ("The value 5 is not of type STRING" 5 string))

(deftest check-type-constant-place.keyword-and-quote
  (list (cct-message (lambda () (eval '(check-type :k integer))))
        (cct-message (lambda () (eval '(check-type 'sym string)))))
  (("The value :K is not of type INTEGER" :k integer)
   ("The value SYM is not of type STRING" sym string)))

(deftest check-type-constant-place.passes-and-type-string
  (list (eval '(check-type 5 integer))
        (eval '(check-type "s" string))
        (first (cct-message (lambda () (eval '(check-type 5 string "a text"))))))
  (nil nil "The value 5 is not a text"))

(deftest check-type-constant-place.variable-unchanged
  (let ((x 5))
    (list (first (cct-message (lambda () (check-type x string))))
          (let ((y 7)) (handler-case (progn (check-type y string) y) (type-error () :caught)))
          (handler-bind ((type-error (lambda (e) (declare (ignore e)) (invoke-restart 'store-value "fixed"))))
            (check-type x string)
            x)))
  ("The value of X is 5, which is not of type STRING." :caught "fixed"))
