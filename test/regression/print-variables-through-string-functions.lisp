;;; PRINC-TO-STRING / PRIN1-TO-STRING / FORMAT NIL read the printer's control variables as they are
;;; bound where they are called: each *PRINT-...* variable, in each of the places that print a
;;; fixnum, a string, a symbol and a list.

(defvar *ptv-list* '(1 (2 3 (4 (5 6))) "str" :kw sym 7 8 9))

(deftest print-variables.base-and-radix
  (list (let ((*print-base* 16)) (princ-to-string 255))
        (let ((*print-base* 16) (*print-radix* t)) (prin1-to-string 255))
        (let ((*print-base* 2)) (format nil "~a" 5))
        (let ((*print-base* 2)) (format nil "~d" 5))
        (let ((*print-radix* t)) (format nil "~a" 10))
        (let ((*print-base* 36)) (prin1-to-string 35)))
  ("FF" "#xFF" "101" "5" "10." "Z"))

(deftest print-variables.escape-readably-case
  (list (let ((*print-escape* nil)) (prin1-to-string "a"))
        (let ((*print-escape* t)) (princ-to-string "a"))
        (prin1-to-string "a") (princ-to-string "a")
        (let ((*print-case* :downcase)) (prin1-to-string 'abc))
        (let ((*print-case* :capitalize)) (format nil "~a" 'abc))
        (let ((*print-readably* t)) (prin1-to-string 'abc))
        )
  ("\"a\"" "a" "\"a\"" "a" "abc" "Abc" "ABC"))

(deftest print-variables.length-level-circle-gensym-array
  (list (let ((*print-length* 3)) (prin1-to-string *ptv-list*))
        (let ((*print-level* 1)) (prin1-to-string *ptv-list*))
        (let ((*print-length* 2) (*print-level* 2)) (format nil "~a" *ptv-list*))
        (let ((*print-circle* t) (c (list 1 2))) (setf (cdr (cdr c)) c) (prin1-to-string c))
        (let ((*print-gensym* nil)) (prin1-to-string (make-symbol "G")))
        (let ((*print-gensym* t)) (prin1-to-string (make-symbol "G")))
        (let ((*print-array* t)) (prin1-to-string (vector 1 2))))
  ("(1 (2 3 (4 (5 6))) \"str\" ...)" "(1 # \"str\" :KW SYM 7 8 9)" "(1 (2 3 ...) ...)"
   "#1=(1 2 . #1#)" "G" "#:G" "#(1 2)"))

(deftest print-variables.pretty-and-margins
  (list (let ((*print-pretty* nil)) (prin1-to-string '(a b c)))
        (let ((*print-pretty* t) (*print-right-margin* 8)) (prin1-to-string '(aaaa bbbb cccc dddd)))
        (let ((*print-pretty* t) (*print-lines* 1) (*print-right-margin* 8)) (prin1-to-string '(aaaa bbbb cccc dddd)))
        (let ((*print-pretty* t) (*print-miser-width* 5)) (princ-to-string '(a b c))))
  ("(A B C)" "(AAAA
 BBBB
 CCCC
 DDDD)" "(AAAA ..)" "(A B C)"))

(deftest print-variables.pprint-dispatch
  (let ((table (copy-pprint-dispatch nil)))
    (set-pprint-dispatch 'integer (lambda (s x) (format s "<~d>" x)) 0 table)
    (list (let ((*print-pretty* t) (*print-pprint-dispatch* table)) (prin1-to-string '(1 2)))
          (let ((*print-pretty* t) (*print-pprint-dispatch* table)) (format nil "~a" 5))
          (let ((*print-pretty* nil) (*print-pprint-dispatch* table)) (prin1-to-string '(1 2)))))
  ("(<1> <2>)" "<5>" "(1 2)"))

(deftest print-variables.format-parameters
  (list (format nil "~5a|" 12) (format nil "~5@a|" 12) (format nil "~a~a" 1 "b") (format nil "x=~a" :k)
        (format nil "~s" "q") (format nil "~10s|" 'ab) (format nil "~:a" nil) (format nil "~d" 1234567890123456789012))
  ("12   |" "   12|" "1b" "x=K" "\"q\"" "AB        |" "()" "1234567890123456789012"))
