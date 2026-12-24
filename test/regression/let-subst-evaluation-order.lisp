;;; A LET whose variables are read once is compiled with the init forms in place of the reads only
;;; where no variable an init reads can change between the two places.

(deftest let-subst-evaluation-order.setf-in-a-later-init
  (let ((x 1))
    (let ((a (+ x 1)) (b (incf x)))
      (+ b a)))
  4)

(deftest let-subst-evaluation-order.local-function-assigns
  (let ((x 1))
    (flet ((f () (setq x 10) 0))
      (let ((a (* x 3)) (b (f)))
        (- b a))))
  -3)

(deftest let-subst-evaluation-order.variable-init-before-call
  (let ((x 1))
    (flet ((f () (setq x 10) 0))
      (let ((a x) (b (f)))
        (- b a))))
  -1)

(deftest let-subst-evaluation-order.variable-init-after-call
  (let ((x 1))
    (flet ((f () (setq x 10) 0))
      (let ((b (f)) (a x))
        (- a b))))
  10)

(deftest let-subst-evaluation-order.assignment-in-the-other-init
  (let ((x 5))
    (let ((a x) (b (setq x 7)))
      (list (- b a))))
  (2))

;; no init can change what the other reads
(deftest let-subst-evaluation-order.unrelated-inits
  (flet ((f (x y)
           (let ((a (+ x 1)) (b (car y)))
             (- b a))))
    (f 1 '(10)))
  8)
