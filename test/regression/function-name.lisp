;; DOTCL:FUNCTION-NAME is the name of a function object: the symbol of a global function, (SETF symbol) of a setf function,
;; the name of a generic function, and NIL for a closure, a lambda and what is not a function.

(defun %fnm-plain (a) a)
(defun (setf %fnm-plain) (v a) (declare (ignore a)) v)
(defgeneric %fnm-gf (a))
(defmethod %fnm-gf ((a integer)) a)
(defun %fnm-closure (x) (lambda (a) (+ a x)))

(deftest function-name.names
  (list (eq (dotcl:function-name #'%fnm-plain) '%fnm-plain)
        (equal (dotcl:function-name #'(setf %fnm-plain)) '(setf %fnm-plain))
        (eq (dotcl:function-name #'%fnm-gf) '%fnm-gf)
        (eq (dotcl:function-name #'car) 'car)
        (eq (dotcl:function-name (symbol-function '+)) '+)
        (dotcl:function-name (%fnm-closure 1))
        (dotcl:function-name (lambda (a) a))
        (dotcl:function-name 5)
        (dotcl:function-name 'car)
        (eq (dotcl:function-name (fdefinition '%fnm-plain)) '%fnm-plain))
  (t t t t t nil nil nil nil t))

(deftest function-name.alias-and-redefinition
  (progn
    (setf (symbol-function '%fnm-alias) #'%fnm-plain)
    (eval '(defun %fnm-redefined (a) a))
    (let ((old (fdefinition '%fnm-redefined)))
      (eval '(defun %fnm-redefined (a) (list a)))
      (list (eq (dotcl:function-name #'%fnm-alias) '%fnm-plain)
            (eq (dotcl:function-name (fdefinition '%fnm-redefined)) '%fnm-redefined)
            (dotcl:function-name old))))
  (t t nil))
