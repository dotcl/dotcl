;;; ~<...~:> and ~:<...~:> take one argument. With none left they signal an error instead of reading NIL.
;;; ~@<...~:> takes the remaining arguments, so it needs none. NIL passed as the argument is valid.
;;; The answers are those of SBCL.

(defmacro fmt-lb-error (form)
  `(handler-case (progn ,form :no-error) (error () :error)))

(deftest format-logical-block-no-arg.prefix-colon-error
  (fmt-lb-error (format nil "~:<abc~:>"))
  :error)

(deftest format-logical-block-no-arg.plain-error
  (list (fmt-lb-error (format nil "~<abc~:>"))
        (fmt-lb-error (format nil "~<abc~;def~:>"))
        (fmt-lb-error (format nil "~:<~A~:>")))
  (:error :error :error))

(deftest format-logical-block-no-arg.consumed-by-earlier-directive
  (fmt-lb-error (format nil "~A ~:<~A~:>" 1))
  :error)

(deftest format-logical-block-no-arg.at-sign-needs-none
  (list (format nil "~@<abc~:>") (format nil "~@<~A ~A~:>" 1 2) (format nil "~@<~A~:>" 1 2))
  ("abc" "1 2" "1"))

(deftest format-logical-block-no-arg.nil-argument-is-valid
  (list (format nil "~:<abc~:>" nil) (format nil "~<abc~:>" nil) (format nil "~<abc~;def~:>" nil)
        (format nil "~:<~@{~A~^ ~}~:>" nil))
  ("(abc)" "abc" "abcdef" "()"))

(deftest format-logical-block-no-arg.list-argument
  (list (format nil "~:<~A ~A~:>" '(1 2)) (format nil "~<(~;~A~;)~:>" '(1))
        (format nil "~:<~@{~A~^ ~}~:>" '(1 2 3)) (format nil "~:<~A~:>" 5) (format nil "~<~A~:>" 5))
  ("(1 2)" "(1)" "(1 2 3)" "5" "5"))

(deftest format-logical-block-no-arg.empty-list-with-required-directive
  (fmt-lb-error (format nil "~:<~A~^ ~A~:>" nil))
  :error)

(deftest format-logical-block-no-arg.nested-inner-without-argument
  (let ((*print-pretty* t) (*print-right-margin* 12))
    (fmt-lb-error (format nil "~:<~W ~:<~W ~_~W~:>~:>" '(aaaa))))
  :error)

(deftest format-logical-block-no-arg.pretty-and-not
  (list (let ((*print-pretty* nil)) (format nil "~:<~W~:>" '((1 2))))
        (let ((*print-pretty* t)) (format nil "~:<~W ~_~W~:>" '(a b)))
        (let ((*print-pretty* nil) (*print-right-margin* 8)) (format nil "~:<~W ~_~W ~_~W~:>" '(aaaa bbbb cccc)))
        (let ((*print-pretty* t) (*print-right-margin* 8)) (format nil "~:<~W ~_~W ~_~W~:>" '(aaaa bbbb cccc))))
  ("((1 2))" "(A B)" "(AAAA BBBB CCCC)" "(AAAA
 BBBB
 CCCC)"))

(deftest format-logical-block-no-arg.nested-and-indent
  (list (let ((*print-pretty* t) (*print-right-margin* 12))
          (format nil "~:<~W ~:<~W ~_~W~:>~:>" '(aaaa (bbbb cccc))))
        (let ((*print-pretty* t) (*print-right-margin* 10)) (format nil "~:<~W ~I~_~W ~_~W~:>" '(defun aaaa bbbb)))
        (let ((*print-pretty* nil) (*print-right-margin* 10)) (format nil "~:<~W ~I~_~W ~_~W~:>" '(defun aaaa bbbb))))
  ("(AAAA (BBBB
       CCCC))" "(DEFUN
 AAAA
 BBBB)" "(DEFUN AAAA BBBB)"))
