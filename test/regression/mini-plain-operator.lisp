;;; The tree-walk evaluator goes straight to the function-call arm for an operator it has
;;; already found to be none of its special forms. What is looked up before that arm (a
;;; local function or macro, a global macro) is still looked up each time.

(defun mpo-eval (form &optional env) (dotcl.cil-compiler::%mini-eval form env))

(defun mpo-f (x) (list :function x))

(deftest mini-plain-operator.function-then-macro
  (let ((form (list 'mpo-f 1)))
    (list (mpo-eval form) (mpo-eval form)
          (progn (eval '(defmacro mpo-f (x) (list 'quote (list :macro x))))
                 (mpo-eval form))
          (progn (fmakunbound 'mpo-f) (remprop 'mpo-f 'x) (mpo-eval '(+ 1 2)))))
  ((:function 1) (:function 1) (:macro 1) 3))

(defun mpo-g (x) (list :global x))

(deftest mini-plain-operator.local-function-and-macro-still-win
  (let ((form (list 'mpo-g 1)))
    (list (mpo-eval form) (mpo-eval form)
          (mpo-eval (list 'flet (list (list 'mpo-g '(x) '(list :local x))) form))
          (mpo-eval (list 'macrolet (list (list 'mpo-g '(x) '(list 'quote (list :macrolet x)))) form))
          (mpo-eval form)))
  ((:global 1) (:global 1) (:local 1) (:macrolet 1) (:global 1)))

(deftest mini-plain-operator.special-forms-and-intrinsics-unaffected
  (list (mpo-eval '(+ 1 2)) (mpo-eval '(+ 1 2))
        (mpo-eval '(if t 1 2)) (mpo-eval '(let ((x 5)) (declare (special x)) x))
        (mpo-eval '(%dotimes-1+ 4)) (mpo-eval '(%dotimes-1+ 4))
        (mpo-eval '((lambda (x) (* x 2)) 21)))
  (3 3 1 5 5 5 42))
