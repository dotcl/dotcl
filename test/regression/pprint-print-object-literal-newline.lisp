;;; A PRINT-OBJECT method that writes a newline character (~% or terpri) with no
;;; logical block of its own, printed inside a pretty list: the newline is a literal
;;; one at the depth of the list (CLHS 22.2.1.4), so it ends the section of the
;;; conditional newline before the object (no break after FOO) and the next line
;;; starts at column 0. The expected strings are SBCL 2.6.8's.

(defstruct (plnl-doc (:constructor plnl-doc (got))) got)
(defmethod print-object ((o plnl-doc) s)
  (format s "~S~%;; => 1" (plnl-doc-got o)))

(defstruct (plnl-box (:constructor plnl-box (got))) got)
(defmethod print-object ((o plnl-box) s)
  (pprint-logical-block (s nil :prefix "<" :suffix ">")
    (format s "~S~:@_~S" (plnl-box-got o) 'tail)))

(defun plnl-print (obj)
  (let ((*print-pretty* t) (*print-right-margin* 80))
    (prin1-to-string obj)))

(deftest pprint-print-object-literal-newline.in-short-list
  (plnl-print (list 'foo (plnl-doc 'a)))
  "(FOO A
;; => 1)")

(deftest pprint-print-object-literal-newline.in-let-form
  (plnl-print (list 'let '((a 1)) 'a (plnl-doc 'a)))
  "(LET ((A 1))
  A
  A
;; => 1)")

(deftest pprint-print-object-literal-newline.own-logical-block-still-indents
  (plnl-print (list 'foo (plnl-box 'a)))
  "(FOO
 <A
  TAIL>)")

(deftest pprint-print-object-literal-newline.no-newline-unchanged
  (plnl-print (list 'foo (plnl-box 'a) 1))
  "(FOO
 <A
  TAIL>
 1)")
