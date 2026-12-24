;;; At (safety 3) THE checks a literal constant, in a test position too; at the default
;;; safety THE stays trusted and no check is added.

(defun tls-safe (form)
  (handler-case (funcall (compile nil `(lambda () (declare (optimize (safety 3))) ,form)))
    (type-error () :err)))

(defun tls-safe-arg (body arg)
  (handler-case (funcall (compile nil `(lambda (x) (declare (optimize (safety 3))) ,body)) arg)
    (type-error () :err)))

(deftest-emitting-only the-literal-safety3.violations
  (list (tls-safe '(the string 1))
        (tls-safe '(the fixnum 1.5))
        (tls-safe '(the (integer 0 5) 7))
        (tls-safe '(the (single-float 0.0 1.0) 2.0))
        (tls-safe '(the null 1))
        (tls-safe '(the (member a b) 'c))
        (tls-safe '(the character 1))
        (tls-safe '(the double-float 1))
        (tls-safe '(let ((x 1)) (the string x)))
        (tls-safe '(let ((x (the string 1))) x))
        (tls-safe '(+ 1 (the string 1)))
        (tls-safe '(progn (the string 1) 2))
        (tls-safe '(list (the string 1))))
  (:err :err :err :err :err :err :err :err :err :err :err :err :err))

(deftest-emitting-only the-literal-safety3.test-position
  (list (tls-safe '(if (the string 1) 1 2))
        (tls-safe '(when (the string 1) 1))
        (tls-safe-arg '(if (the string x) 1 2) 5)
        (tls-safe-arg '(and (the string x) 1) 5)
        (tls-safe-arg '(not (the string x)) 5)
        (tls-safe-arg '(cond ((the string x) 1) (t 2)) 5))
  (:err :err :err :err :err :err))

(deftest-emitting-only the-literal-safety3.valid-values-pass
  (list (tls-safe '(the string "a"))
        (tls-safe '(the fixnum 1))
        (tls-safe '(the (integer 0 5) 5))
        (tls-safe '(the (or string fixnum) 1))
        (tls-safe '(the list nil))
        (tls-safe '(the symbol 'a))
        (tls-safe '(the t 1))
        (tls-safe '(the (values fixnum) 1))
        (tls-safe '(if (the string "a") 1 2))
        (tls-safe-arg '(if (the string x) 1 2) "a")
        (tls-safe-arg '(if (the (or null string) x) 1 2) nil)
        (tls-safe-arg '(if (the t x) 1 2) nil))
  ("a" 1 5 1 nil a 1 1 1 1 2 2))

(deftest-emitting-only the-literal-safety3.default-safety-trusts
  (list (funcall (compile nil '(lambda () (the string 1))))
        (funcall (compile nil '(lambda () (the fixnum 1.5))))
        (funcall (compile nil '(lambda (x) (if (the string x) 1 2))) 5))
  (1 1.5 1))
