;;; PPRINT-LOGICAL-BLOCK takes the keywords :PREFIX, :PER-LINE-PREFIX and :SUFFIX: any other keyword, an odd keyword list, or
;;; :PREFIX together with :PER-LINE-PREFIX is a program error when the form is expanded (CLHS), and the valid forms print as before.

(defun %plbk-err (form)
  (handler-case (progn (eval form) :no-error) (program-error () :program-error) (error () :other-error)))

(deftest pprint-logical-block-keywords.errors
  (list (%plbk-err '(pprint-logical-block (nil '(1) :bogus 1) 1))
        (%plbk-err '(pprint-logical-block (nil '(1) :prefix "(" :per-line-prefix ";") 1))
        (%plbk-err '(pprint-logical-block (nil '(1) :per-line-prefix ";" :prefix "(") 1))
        (%plbk-err '(pprint-logical-block (nil '(1) :prefix) 1))
        (%plbk-err '(pprint-logical-block (nil '(1) :prefix "(" :suffix ")" :zzz 2) 1)))
  (:program-error :program-error :program-error :program-error :program-error))

(deftest pprint-logical-block-keywords.valid-forms
  (list (with-output-to-string (s) (pprint-logical-block (s '(1 2 3)) (write 1 :stream s)))
        (with-output-to-string (s) (pprint-logical-block (s '(1 2) :prefix "(" :suffix ")") (write (pprint-pop) :stream s)))
        (with-output-to-string (s) (pprint-logical-block (s '(1 2) :per-line-prefix ";") (write (pprint-pop) :stream s)))
        (with-output-to-string (s) (pprint-logical-block (s '(1 2) :suffix "]" :prefix "[") (write (pprint-pop) :stream s)))
        (with-output-to-string (s) (pprint-logical-block (s '(1 2) :prefix "<" :prefix "(" :suffix ">" :suffix ")") (write (pprint-pop) :stream s))))
  ("1" "(1)" ";1" "[1]" "<1>"))
