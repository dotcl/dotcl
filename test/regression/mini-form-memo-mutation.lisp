;;; The tree-walk evaluator remembers what it works out about a form (the analysis of a lambda
;;; form, the rewrite of a HANDLER-CASE, the value of a LOAD-TIME-VALUE, that the shape was
;;; checked). A program may build a form, evaluate it, change it in place and evaluate it again:
;;; the second evaluation must see the change, and an unchanged form must still use what was
;;; remembered. %MINI-EVAL is called directly so the tests mean the same compiled, interpreted
;;; and emit-free.

(defun mfm-eval (form) (dotcl.cil-compiler::%mini-eval form nil))

(deftest mini-form-memo-mutation.lambda-body
  (let ((f (list 'lambda '(x) 'x)))
    (list (funcall (mfm-eval (list 'function f)) 1)
          (progn (setf (cddr f) '((* x 10))) (funcall (mfm-eval (list 'function f)) 1))
          (progn (setf (car (cddr f)) '(+ x 100)) (funcall (mfm-eval (list 'function f)) 1))))
  (1 10 101))

(deftest mini-form-memo-mutation.lambda-list
  (let ((f (list 'lambda '(x) 'x)))
    (list (funcall (mfm-eval (list 'function f)) 1)
          (progn (setf (cadr f) '(x y) (cddr f) '((list x y))) (funcall (mfm-eval (list 'function f)) 1 2))
          (progn (setf (car (cadr f)) 'z (car (cddr f)) '(list z y)) (funcall (mfm-eval (list 'function f)) 3 4))))
  (1 (1 2) (3 4)))

(deftest mini-form-memo-mutation.lambda-list-changed-in-place
  ;; the lambda list is the same list object, changed by PUSH: its shape (the number of
  ;; arguments it takes) is the new one
  (let* ((params (list 'x)) (f (list 'lambda params 'x)))
    (list (funcall (mfm-eval (list 'function f)) 1)
          (progn (push 'y (cdr params)) (setf (cddr f) '((list x y)))
                 (funcall (mfm-eval (list 'function f)) 1 2))
          (handler-case (funcall (mfm-eval (list 'function f)) 1) (error () :arity-error))))
  (1 (1 2) :arity-error))

(deftest mini-form-memo-mutation.lambda-declaration
  (let ((f (list 'lambda '(x) 'x)))
    (list (funcall (mfm-eval (list 'function f)) 1)
          (progn (setf (cddr f) '("doc" (declare (ignorable x)) (list x))) (funcall (mfm-eval (list 'function f)) 5))))
  (1 (5)))

(deftest mini-form-memo-mutation.flet
  (let ((f (list 'flet (list (list 'g '(x) 'x)) '(g 1))))
    (list (mfm-eval f)
          (progn (setf (second (car (second f))) '(x y))
                 (setf (cddr (car (second f))) '((+ x y)))
                 (setf (third f) '(g 1 2))
                 (mfm-eval f))))
  (1 3))

(deftest mini-form-memo-mutation.labels
  (let ((f (list 'labels (list (list 'g '(n) '(if (< n 1) 0 (+ n (g (- n 1)))))) '(g 3))))
    (list (mfm-eval f)
          (progn (setf (cddr (car (second f))) '((* n 2))) (mfm-eval f))))
  (6 6))

(deftest mini-form-memo-mutation.handler-case
  (let ((f (list 'handler-case '(error "x") (list 'error '() :first))))
    (list (mfm-eval f)
          (progn (setf (cddr f) (list (list 'error '() :second))) (mfm-eval f))
          (progn (setf (cadr f) '(+ 1 2)) (mfm-eval f))))
  (:first :second 3))

(deftest mini-form-memo-mutation.load-time-value
  (let ((f (list 'load-time-value '(list 1))))
    (let* ((a (mfm-eval f)) (b (mfm-eval f)))
      (setf (cadr f) ''(2))
      (list (eq a b) a (mfm-eval f))))
  (t (1) (2)))

(deftest mini-form-memo-mutation.shape-checked-form-changed
  (let ((f (list 'quote 'a)))
    (list (mfm-eval f)
          (progn (setf (cddr f) '(b)) (handler-case (mfm-eval f) (error () :error)))
          (progn (setf (cddr f) nil) (mfm-eval f))))
  (a :error a))

(deftest mini-form-memo-mutation.unchanged-forms-use-the-memory
  ;; what is remembered about a form is kept when the form is met the second time (a form
  ;; evaluated once is not worth an entry), and then used as long as the form is unchanged
  (let* ((lf (list 'lambda '(x) '(* x 2)))
         (fn (list 'function lf))
         (q (list 'quote 'a))
         (once (progn (mfm-eval fn) (mfm-eval q) (list (dotcl-internal::%mini-memo lf)
                                                       (dotcl-internal::%mini-form-ok-p q))))
         (a1 (progn (mfm-eval fn) (dotcl-internal::%mini-memo lf)))
         (a2 (progn (mfm-eval fn) (dotcl-internal::%mini-memo lf)))
         (s1 (progn (mfm-eval q) (dotcl-internal::%mini-form-ok-p q)))
         (s2 (progn (mfm-eval q) (dotcl-internal::%mini-form-ok-p q))))
    (list (list (and a1 (eq a1 a2) t) (and s1 (eq s1 s2) t) (equal once '(nil nil)))
          (progn (setf (cddr lf) '((* x 3))) (mfm-eval fn) (mfm-eval fn) (eq a1 (dotcl-internal::%mini-memo lf)))))
  ((t t t) nil))

;;; What is remembered about a lambda form, a FLET definition and a HANDLER-CASE form lives in a
;;; table of recent forms that holds each form's key: a form that lands on the slot of another one
;;; pushes it out, and is never answered with the other's analysis.
(deftest mini-form-memo-mutation.many-forms-more-than-the-table-holds
  (let* ((n 40000)
         (forms (loop for i below n
                      collect (list 'handler-case
                                    (list 'funcall (list 'function (list 'lambda '(x) (list '+ 'x i))) 1)
                                    (list 'error '() :err))))
         (ok t))
    (dotimes (round 3)
      (loop for f in forms for i from 0
            do (unless (eql (mfm-eval f) (+ 1 i)) (setq ok nil))))
    ;; then change a few in place: they must see it
    (loop for f in forms for i from 0 below 100
          do (setf (cddr (cadr (cadr (cadr f)))) '((* x 5))))
    (list ok (mfm-eval (first forms)) (mfm-eval (nth 99 forms)) (mfm-eval (nth 100 forms)) (mfm-eval (car (last forms)))))
  (t 5 5 101 40000))

(deftest mini-form-memo-mutation.flet-definitions-more-than-the-table-holds
  (let* ((forms (loop for i below 20000
                      collect (list 'flet (list (list 'g '(x) (list '+ 'x i))) '(g 1))))
         (ok t))
    (dotimes (round 3)
      (loop for f in forms for i from 0 do (unless (eql (mfm-eval f) (+ 1 i)) (setq ok nil))))
    (setf (cddr (car (second (nth 7 forms)))) '((* x 100)))
    (list ok (mfm-eval (nth 7 forms)) (mfm-eval (nth 8 forms))))
  (t 100 9))

;;; A macro redefined, or a structure redefined, between two evaluations of the same lambda form:
;;; the analysis remembered for the form does not hold on to either.
(deftest mini-form-memo-mutation.macro-redefined-between-evaluations
  (let ((f (list 'function (list 'lambda '(x) '(mfm-m x)))))
    (eval '(defmacro mfm-m (a) (list '+ a 1)))
    (let ((r1 (funcall (mfm-eval f) 1)) (r2 (funcall (mfm-eval f) 1)))
      (eval '(defmacro mfm-m (a) (list '* a 100)))
      (list r1 r2 (funcall (mfm-eval f) 1) (funcall (mfm-eval f) 2))))
  (2 2 100 200))

(deftest mini-form-memo-mutation.structure-redefined-between-evaluations
  (let ((f (list 'function (list 'lambda '(s) '(mfm-s-a s)))))
    (eval '(defstruct (mfm-s (:conc-name mfm-s-)) a))
    (let* ((r1 (funcall (mfm-eval f) (eval '(make-mfm-s :a 1))))
           (r2 (funcall (mfm-eval f) (eval '(make-mfm-s :a 2)))))
      (eval '(defstruct (mfm-s (:conc-name mfm-s-)) b a))
      (list r1 r2 (funcall (mfm-eval f) (eval '(make-mfm-s :a 3 :b 4))))))
  (1 2 3))
