;;; A variable and a local function (FLET / LABELS) of the same name, both used two lambdas down, with the
;;; function closing over a variable: the variable used to be taken for the function's own capture, so the
;;; inner lambda called the variable's value (a "not of type FUNCTION" error).

(defun %ffvn-call (fn) (funcall fn))

(defun %ffvn-flet-setq (f)
  (let ((r nil))
    (flet ((f (x) (setf r x)))
      (%ffvn-call (lambda () (%ffvn-call (lambda () (list (f 2) f))))))))

(defun %ffvn-flet-read (f)
  (let ((r 10))
    (flet ((f (x) (+ r x)))
      (%ffvn-call (lambda () (%ffvn-call (lambda () (list f (f 2)))))))))

(defun %ffvn-labels (f)
  (let ((r 0))
    (labels ((f (x) (if (> x 0) (progn (incf r) (f (1- x))) r)))
      (%ffvn-call (lambda () (%ffvn-call (lambda () (list (f 3) f))))))))

(deftest flet-function-and-variable-same-name-nested.flet-setq
  (%ffvn-flet-setq 7)
  (2 7))

(deftest flet-function-and-variable-same-name-nested.flet-read
  (%ffvn-flet-read 7)
  (7 12))

(deftest flet-function-and-variable-same-name-nested.labels
  (%ffvn-labels 7)
  (3 7))
