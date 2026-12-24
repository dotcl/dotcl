;;; A pprint-logical-block over a list whose cdr is itself, with *print-circle* true: the root
;;; carries the label ("#1=(1 . #1#)", as SBCL prints it), so the text can be read back.

(defun %plb-one-cell-circle (&optional (n 1))
  (let ((l (loop for i from 1 to n collect i)))
    (setf (cdr (last l)) l)
    l))

(defun %plb-text (obj)
  (let ((*print-circle* t) (*print-pretty* t))
    (with-output-to-string (s)
      (pprint-logical-block (s obj :prefix "(" :suffix ")")
        (loop (write (pprint-pop) :stream s) (pprint-exit-if-list-exhausted) (write-char #\Space s))))))

(deftest plb-one-cell-circle.label
  (%plb-text (%plb-one-cell-circle 1))
  "#1=(1 . #1#)")

(deftest plb-one-cell-circle.reads-back
  (let* ((text (%plb-text (%plb-one-cell-circle 1)))
         (*read-eval* nil)
         (back (let ((*print-circle* t)) (read-from-string text))))
    (list (eq back (cdr back)) (car back)))
  (t 1))

(deftest plb-one-cell-circle.longer-cycles-unchanged
  (list (%plb-text (%plb-one-cell-circle 2)) (%plb-text (%plb-one-cell-circle 3)))
  ("(1 . #1=(2 1 . #1#))" "(1 . #1=(2 3 1 . #1#))"))

(deftest plb-one-cell-circle.plain-and-shared-unchanged
  (let ((a (list 1 2)))
    (list (%plb-text (list 1 2 3)) (%plb-text (list a a))))
  ("(1 2 3)" "(#1=(1 2) #1#)"))
