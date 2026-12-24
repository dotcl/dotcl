;;; A LET-bound lambda stays a closure when something the rewrite into a local function does not see
;;; reads the variable, or would see the rewritten call.

(deftest let-lambda-to-flet.later-init-macro
  (macrolet ((gf () 'f))
    (let* ((f (lambda () 7))
           (a (gf)))
      (list (funcall f) (functionp a))))
  (7 t))

(deftest let-lambda-to-flet.later-init-symbol-macro
  (funcall (lambda (x)
             (symbol-macrolet ((hx x))
               (let* ((x (lambda () 7))
                      (a hx))
                 (list (funcall x) (functionp a)))))
           1)
  (7 t))

(deftest let-lambda-to-flet.later-init-funcall-by-macro
  (macrolet ((call (g) `(funcall ,g))
             (gf () 'f))
    (let* ((f (lambda () 7))
           (a (call (gf))))
      (list (funcall f) a)))
  (7 7))

(deftest let-lambda-to-flet.later-binding-of-the-name
  (let* ((f (lambda () 1))
         (f #'list))
    (funcall f))
  nil)

(deftest let-lambda-to-flet.macro-quotes-the-call
  (macrolet ((show (x) `(list ',x ,x)))
    (let ((f (lambda () 1)))
      (show (funcall f))))
  ((funcall f) 1))

(deftest let-lambda-to-flet.macrolet-in-the-lambda
  (let ((z 1))
    (let ((f (lambda () (macrolet ((m () 'z)) (m)))))
      (let ((z 2))
        (list z (funcall f)))))
  (2 1))

(deftest let-lambda-to-flet.later-plain-init
  (let* ((f (lambda (x) (1+ x)))
         (a (funcall f 1)))
    (list a (funcall f a)))
  (2 3))

(deftest let-lambda-to-flet.later-lambda-reads-by-macro
  (macrolet ((gf () 'f))
    (let* ((f (lambda () 7))
           (g (lambda () (functionp (gf)))))
      (list (funcall f) (funcall g))))
  (7 t))

(deftest let-lambda-to-flet.later-lambda-default-reads-by-macro
  (macrolet ((gf () 'f))
    (let* ((f (lambda () 7))
           (g (lambda (&optional (q (gf))) (functionp q))))
      (list (funcall f) (funcall g))))
  (7 t))

(deftest let-lambda-to-flet.later-lambda-reads-by-symbol-macro
  (funcall (lambda (x)
             (symbol-macrolet ((hx x))
               (let* ((x (lambda () 7))
                      (y (lambda (&optional (q hx)) (functionp q))))
                 (list (funcall x) (funcall y)))))
           1)
  (7 t))
