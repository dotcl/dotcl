;;; A user CONS dispatch entry under *print-circle*: the "#n=" of a shared or circular cons that is
;;; not the root goes out before the text of the cons. Removing the standard entries of an OR of
;;; operators from a copied table.

(defun pdnl-brace (s l)
  (pprint-logical-block (s l :prefix "{" :suffix "}")
    (loop (pprint-exit-if-list-exhausted)
          (write (pprint-pop) :stream s)
          (pprint-exit-if-list-exhausted)
          (write-char #\Space s)
          (pprint-newline :fill s))))

(defun pdnl-print (obj &optional (margin 60))
  (let ((tb (copy-pprint-dispatch nil)))
    (set-pprint-dispatch 'cons #'pdnl-brace 0 tb)
    (let ((*print-pprint-dispatch* tb) (*print-circle* t) (*print-pretty* t)
          (*print-right-margin* margin))
      (write-to-string obj))))

(deftest pprint-dispatch-labels.nonroot-circular
  (let ((c (list 1 2)))
    (setf (cdr (cdr c)) c)
    (list (pdnl-print c)
          (pdnl-print (list 0 c))
          (pdnl-print (list c 0))
          (pdnl-print (list 0 (list c)))))
  ("#1={1 2 . #1#}" "{0 #1={1 2 . #1#}}" "{#1={1 2 . #1#} 0}" "{0 {#1={1 2 . #1#}}}"))

(deftest pprint-dispatch-labels.shared
  (let* ((x (list 1 2)) (y (list x x)))
    (list (pdnl-print (list x x))
          (pdnl-print (list y y))
          (pdnl-print (list 0 x x 9))))
  ("{#1={1 2} #1#}" "{#1={#2={1 2} #2#} #1#}" "{0 #1={1 2} #1# 9}"))

(deftest pprint-dispatch-labels.no-label-without-sharing
  (list (pdnl-print (list 1 (list 2 3) (list 4 (list 5))))
        (pdnl-print (list 1 2 3) 5))
  ("{1 {2 3} {4 {5}}}" "{1 2
 3}"))

(deftest pprint-dispatch-labels.remove-or-of-operators
  (let ((tb (copy-pprint-dispatch nil)))
    (set-pprint-dispatch '(cons (or (eql quote) (eql function))) nil 0 tb)
    (let ((*print-pprint-dispatch* tb) (*print-pretty* t))
      (list (write-to-string ''a) (write-to-string '#'car)
            (write-to-string '(let ((x 1)) x))
            (let ((*print-pprint-dispatch* (copy-pprint-dispatch nil)))
              (write-to-string ''a)))))
  ("(QUOTE A)" "(FUNCTION CAR)" "(LET ((X 1))
  X)" "'A"))
