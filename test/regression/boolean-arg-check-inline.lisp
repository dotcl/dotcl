;;; A parameter declared BOOLEAN (or (MEMBER ... T NIL ...)) is checked by reference
;;; comparison against T and NIL in the compiled entry; only a failure reaches the
;;; general type test, which reports it. The values and the error are as before.

(setf dotcl:*save-sil* t)

(defun %bac-b (a b) (declare (type boolean a b)) (list a b))
(defun %bac-m (a) (declare (type (member :x t nil) a)) a)
(defun %bac-e (a) (declare (type (eql nil) a)) a)

(deftest-compiled-only boolean-arg-check-inline.no-general-call-on-the-fast-path
  ;; the SIL compares the argument with T and NIL itself
  (not (null (search "(LDSFLD T.Instance) (BEQ" (%flat-text (dotcl:function-sil #'%bac-b)))))
  t)

(deftest boolean-arg-check-inline.values
  (list (%bac-b t nil) (%bac-b nil t) (%bac-m :x) (%bac-m t) (%bac-m nil) (%bac-e nil))
  ((t nil) (nil t) :x t nil nil))

(deftest boolean-arg-check-inline.errors
  (flet ((te (thunk) (handler-case (progn (funcall thunk) :no-error) (type-error (e) (type-error-expected-type e)))))
    (list (te (lambda () (%bac-b 1 nil)))
          (te (lambda () (%bac-b t :x)))
          (te (lambda () (%bac-m :y)))
          (te (lambda () (%bac-e t)))))
  (boolean boolean (member :x t nil) (eql nil)))
