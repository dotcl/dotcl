;;; Small functions that return (VALUES), a boxed double or a fixnum link no debugger frame.
;;; What they return and how a caller reads it must not change.

(defun lvb-none (x) (declare (ignore x)) (values))
(defun lvb-double (x) (declare (type double-float x)) (* x 2d0))
(defun lvb-fixnum (n) (declare (type fixnum n)) (logand n 255))
(defun lvb-none-typed (x) (declare (type double-float x) (ignore x)) (values))
(defun lvb-two () (values 1 2))

(deftest leaf-values-box.mvl-none (multiple-value-list (lvb-none 1)) nil)
(deftest leaf-values-box.mvl-none-typed (multiple-value-list (lvb-none-typed 1d0)) nil)
(deftest leaf-values-box.single-position (list (lvb-none 1) (lvb-none-typed 2d0)) (nil nil))
(deftest leaf-values-box.mv-call
  (multiple-value-call #'list (lvb-none 1) (lvb-two) (lvb-none-typed 1d0) (lvb-two)) (1 2 1 2))
(deftest leaf-values-box.mvb
  (multiple-value-bind (a b) (lvb-none 1) (list a b)) (nil nil))
(deftest leaf-values-box.after-two-values
  (progn (lvb-two) (lvb-none 1) (multiple-value-list (lvb-none 1))) nil)
(deftest leaf-values-box.single-after-none
  (progn (lvb-none 1) (list (lvb-two))) (1))
(deftest leaf-values-box.unwind-protect
  (let ((log nil))
    (list (multiple-value-list (unwind-protect (lvb-two) (push (lvb-none 1) log) (lvb-none 1)))
          log))
  ((1 2) (nil)))
(deftest leaf-values-box.double (lvb-double 1.5d0) 3d0)
(deftest leaf-values-box.double-sum
  (let ((s 0d0)) (dotimes (i 5) (incf s (lvb-double (float i 1d0)))) s) 20d0)
(deftest leaf-values-box.fixnum (list (lvb-fixnum 300) (lvb-fixnum -1) (lvb-fixnum 70000)) (44 255 112))
(deftest leaf-values-box.wrong-type-signals
  (handler-case (funcall 'lvb-double "x") (type-error () :type-error))
  :type-error)
