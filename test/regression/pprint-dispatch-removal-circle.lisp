;;; A user CONS dispatch entry whose function opens a logical block on a circular list under
;;; *print-circle*, removing a standard entry from a copy of the table, and PPRINT-DISPATCH's table argument.

(defun pdrc-brace (s l)
  (pprint-logical-block (s l :prefix "{" :suffix "}")
    (loop (pprint-exit-if-list-exhausted)
          (write (pprint-pop) :stream s)
          (pprint-exit-if-list-exhausted)
          (write-char #\Space s)
          (pprint-newline :fill s))))

(defun pdrc-print (obj table)
  (let ((*print-pprint-dispatch* table) (*print-circle* t) (*print-pretty* t))
    (write-to-string obj)))

(deftest pprint-dispatch.circular-user-block
  (let ((tb (copy-pprint-dispatch nil)) (l (list 1 2)))
    (setf (cdr (cdr l)) l)
    (set-pprint-dispatch 'cons #'pdrc-brace 0 tb)
    (list (pdrc-print l tb)
          (pdrc-print (list 1 2 3) tb)))
  ("#1={1 2 . #1#}" "{1 2 3}"))

(deftest pprint-dispatch.remove-standard-quote-entry
  (let ((tb (copy-pprint-dispatch nil)) (std (copy-pprint-dispatch nil)))
    (set-pprint-dispatch '(cons (eql quote)) nil 0 tb)
    (let ((*print-pretty* t))
      (list (let ((*print-pprint-dispatch* tb)) (write-to-string ''a))
            (let ((*print-pprint-dispatch* std)) (write-to-string ''a))
            (let ((*print-pprint-dispatch* tb)) (write-to-string '#'f))
            (let ((*print-pprint-dispatch* tb)) (write-to-string (quote (let ((x 1)) x)))))))
  ("(QUOTE A)" "'A" "#'F" "(LET ((X 1))
  X)"))

(deftest pprint-dispatch.table-argument-checked
  (list (handler-case (pprint-dispatch 1 5) (type-error () :err))
        (multiple-value-bind (f found) (pprint-dispatch 1 nil) (list (functionp f) found)))
  (:err (t nil)))
