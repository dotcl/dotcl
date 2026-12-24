;;; The tree-walk evaluator's memo of what it works out about a list or form is a table of fixed size, not
;;; one entry per form kept for as long as the form lives. Its values hold the forms that are the keys of
;;; other entries; as weak entries they made every garbage collection promote them one link per pass over
;;; all the dependent handles, and a forced collection late in a long interpreter run took seconds (the
;;; full-tier interpreter run of this suite hung for an hour on it). %MINI-EVAL is called directly so the
;;; test means the same compiled, interpreted and emit-free.

(defun mmb-eval (form) (dotcl.cil-compiler::%mini-eval form nil))

(defun mmb-memo-count () (dotnet:static "DotCL.Runtime" "MiniMemoCount"))

;;; Far more distinct lambda forms than the table holds, each evaluated twice (a form is remembered when
;;; it is met a second time): the count of entries stays within the table, and every answer is right.
(deftest mini-memo-bounded.count-stays-within-the-table
  (let ((wrong 0))
    (dotimes (i 40000)
      (let ((f (list 'lambda (list 'x) (list '+ 'x i))))
        (dotimes (k 2)
          (unless (eql (funcall (mmb-eval (list 'function f)) 1) (+ 1 i)) (incf wrong)))))
    (list wrong (<= (mmb-memo-count) 16384)))
  (0 t))

;;; What the memo holds is used again: the same form, evaluated again after other forms went through,
;;; still gives its answer (found in the table or worked out again).
(deftest mini-memo-bounded.a-form-met-again
  (let ((f (list 'lambda (list 'x 'y) '(list y x))))
    (list (funcall (mmb-eval (list 'function f)) 1 2)
          (progn (dotimes (i 3000) (funcall (mmb-eval (list 'function (list 'lambda '(x) i))) 0))
                 (funcall (mmb-eval (list 'function f)) 3 4))))
  ((2 1) (4 3)))
