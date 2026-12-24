;;; (VALUES) returned from a function publishes the count only; every consumer of
;;; the empty value list must still see no values, and a single-value consumer NIL.

(defun vzr-none () (values))
(defun vzr-two () (values 1 2))
(defun vzr-two-mixed (x) (if x (values) (values 7 8)))

(deftest values-zero-return.mvl (multiple-value-list (vzr-none)) nil)
(deftest values-zero-return.single (list (vzr-none)) (nil))
(deftest values-zero-return.mvb
  (multiple-value-bind (a b) (vzr-none) (list a b)) (nil nil))
(deftest values-zero-return.nth-value (nth-value 0 (vzr-none)) nil)
(deftest values-zero-return.mv-call
  (multiple-value-call #'list (vzr-none) (vzr-two) (vzr-none)) (1 2))
(deftest values-zero-return.mv-prog1
  (multiple-value-list (multiple-value-prog1 (vzr-none) (vzr-two))) nil)
(deftest values-zero-return.unwind-protect
  (multiple-value-list (unwind-protect (vzr-none) (vzr-two))) nil)
(deftest values-zero-return.after-two-values
  (progn (vzr-two) (vzr-none) (multiple-value-list (vzr-none))) nil)
(deftest values-zero-return.single-then-mvl
  (progn (vzr-two) (let ((x (vzr-none))) (list x (multiple-value-list (vzr-two-mixed nil)))))
  (nil (7 8)))
(deftest values-zero-return.in-if
  (list (if (vzr-none) 1 2) (multiple-value-list (vzr-two-mixed t))) (2 nil))
(deftest values-zero-return.two-values-single-consumer
  (let ((x (vzr-two))) (list x (multiple-value-list (vzr-none)))) (1 nil))
