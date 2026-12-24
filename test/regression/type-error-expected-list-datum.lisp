;;; A cons given where a character or a string designator was expected: the type-error names
;;; that type (it used to be NIL, because a cons datum suppressed the inferred type).

(defmacro %tel (form)
  `(handler-case ,form
     (type-error (e) (list (type-error-datum e) (type-error-expected-type e)))
     (error (e) (list :other (type-of e)))))

(deftest type-error-list-datum.character
  (list (%tel (char-upcase (list 1))) (%tel (char-code (list 1))) (%tel (alpha-char-p (list 1)))
        (%tel (char-equal (list 1) #\a)))
  (((1) character) ((1) character) ((1) character) ((1) character)))

(deftest type-error-list-datum.string-designator
  (list (%tel (string-upcase (list 1))) (%tel (string= (list 1) "a")) (%tel (string-trim "a" (list 1)))
        (%tel (name-char (list 1))))
  (((1) (or string symbol character)) ((1) (or string symbol character))
   ((1) (or string symbol character)) ((1) (or string symbol character))))
