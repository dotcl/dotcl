;;; A LET* variable bound to a lambda that a later init of the same LET* calls is bound as written: the
;;; rewrite of a lambda variable used only as (FUNCALL V ...) into a local function looks at the body only,
;;; and used to drop the binding, leaving the later init to read an unbound variable.

(defun %lsl-later-init (items)
  (let* ((pred (lambda (x) (consp x)))
         (kept (loop for x in items when (funcall pred x) collect (car x))))
    (list kept (funcall pred 1))))

(defun %lsl-body-only (items)
  (let ((pred (lambda (x) (consp x))))
    (mapcar (lambda (x) (funcall pred x)) items)))

(defun %lsl-two-lambdas (n)
  (let* ((add (lambda (x) (+ x n)))
         (twice (lambda (x) (funcall add (funcall add x))))
         (r (funcall twice 1)))
    (list r (funcall add 0))))

(deftest let-star-lambda-used-by-later-init.values
  (list (%lsl-later-init '((a 1) b (c 3)))
        (%lsl-body-only '((a) 2))
        (%lsl-two-lambdas 10))
  (((a c) nil) (t nil) (21 10)))
