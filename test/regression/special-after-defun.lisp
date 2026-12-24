;;; A DEFVAR that comes after a DEFUN does not make the parameters and bindings of that function special: the
;;; function was processed when the name was a lexical variable (CLHS leaves this implementation dependent;
;;; compiled code, SBCL and the tree-walk evaluator of an emit-free build all answer the same). A DEFVAR
;;; before the DEFUN, a LOCALLY special declaration and the standard specials bind dynamically.

(defmacro sad-eval (&rest forms) `(progn ,@(mapcar (lambda (f) `(eval ',f)) forms)))

(deftest special-after-defun.lambda-parameter-of-a-closure
  (progn
    (sad-eval (defun sad-mk3 () (lambda (sad-late) (symbol-value 'sad-late)))
              (defvar sad-late :global))
    (funcall (funcall (function sad-mk3)) 1))
  :global)

(deftest special-after-defun.closure-with-an-outer-parameter
  (progn
    (sad-eval (defun sad-mk4 (early) (lambda (sad-late2) (list early (symbol-value 'sad-late2))))
              (defvar sad-late2 :g2))
    (funcall (funcall (function sad-mk4) 0) 1))
  (0 :g2))

(deftest special-after-defun.defun-parameters
  (progn
    (sad-eval (defun sad-f5 (sad-p1 &optional (sad-p2 5) &key (sad-p3 6))
                (list (symbol-value 'sad-p1) (symbol-value 'sad-p2) (symbol-value 'sad-p3)))
              (defvar sad-p1 :a) (defvar sad-p2 :b) (defvar sad-p3 :c))
    (sad-f5 1))
  (:a :b :c))

(deftest special-after-defun.let-let*-and-multiple-value-bind
  (progn
    (sad-eval (defun sad-f6 (x) (list (let ((sad-l1 x)) (symbol-value 'sad-l1))
                                      (let* ((sad-l2 x)) (symbol-value 'sad-l2))
                                      (multiple-value-bind (sad-l3) x (symbol-value 'sad-l3))))
              (defvar sad-l1 :g1) (defvar sad-l2 :g2) (defvar sad-l3 :g3))
    (sad-f6 7))
  (:g1 :g2 :g3))

(deftest special-after-defun.defvar-before-the-defun-binds-dynamically
  (progn
    (sad-eval (defvar sad-early :e)
              (defun sad-h (sad-early) (symbol-value 'sad-early))
              (defun sad-h2 () (lambda (sad-early) (symbol-value 'sad-early)))
              (defun sad-h3 (x) (let ((sad-early x)) (symbol-value 'sad-early))))
    (list (sad-h 1) (funcall (sad-h2) 2) (sad-h3 3) (symbol-value 'sad-early)))
  (1 2 3 :e))

(deftest special-after-defun.a-redefinition-after-the-defvar-binds-dynamically
  (progn
    (sad-eval (defun sad-r (sad-redef) (symbol-value 'sad-redef))
              (defvar sad-redef :g)
              (defun sad-r2 (sad-redef) (symbol-value 'sad-redef)))
    (list (sad-r 1) (sad-r2 2)))
  (:g 2))

(deftest special-after-defun.local-declaration-and-standard-specials
  (progn
    (sad-eval (defun sad-d (sad-dp) (declare (special sad-dp)) (symbol-value 'sad-dp))
              (defun sad-base (*print-base*) (princ-to-string 10))
              (defun sad-lam () (lambda (*print-base*) (princ-to-string 10))))
    (list (sad-d 5) (sad-base 2) (funcall (sad-lam) 16)))
  (5 "1010" "A"))

