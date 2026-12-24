;;; DO-SYMBOLS, DO-EXTERNAL-SYMBOLS and DO-ALL-SYMBOLS check the shape of their (var [package [result]])
;;; clause the way DOLIST and DOTIMES check theirs: a clause that is not a list of the right length
;;; whose first element is a symbol is a PROGRAM-ERROR, not silently dropped parts. Every expected
;;; value is what SBCL gives as well.

(defmacro %dsc (form)
  `(handler-case (eval ',form) (program-error () :program-error)))

(deftest do-symbols-clause-shape.not-a-list
  (list (%dsc (do-symbols s)) (%dsc (do-external-symbols s)) (%dsc (do-all-symbols s)))
  (:program-error :program-error :program-error))

(deftest do-symbols-clause-shape.too-long
  (list (%dsc (do-symbols (s :cl 1 2))) (%dsc (do-external-symbols (s :cl 1 2))) (%dsc (do-all-symbols (s 1 2))))
  (:program-error :program-error :program-error))

(deftest do-symbols-clause-shape.var-not-a-symbol
  (list (%dsc (do-symbols (5 :cl))) (%dsc (do-symbols ())))
  (:program-error :program-error))

(deftest do-symbols-clause-shape.missing
  (list (%dsc (do-external-symbols)) (%dsc (do-all-symbols)))
  (:program-error :program-error))

(deftest do-symbols-clause-shape.var-only
  (list (%dsc (do-external-symbols (s))) (%dsc (do-symbols (s) (return :one))))
  (nil :one))

(deftest do-symbols-clause-shape.well-formed
  (list (%dsc (do-symbols (s :keyword) (return (keywordp s))))
        (%dsc (let ((n 0)) (do-symbols (s :cl n) (incf n)) (> n 900)))
        (%dsc (do-external-symbols (s :cl :done) (return (symbolp s))))
        (%dsc (do-all-symbols (s :done) (return :x))))
  (t t t :x))
