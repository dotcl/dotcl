;;; Generic functions with EQL specializers on NIL and T run from the loose cache like the ones on keywords and numbers.

(defgeneric eqn-f (x))
(defmethod eqn-f ((x (eql nil))) :nil)
(defmethod eqn-f ((x (eql t))) :t)
(defmethod eqn-f ((x (eql :k))) :k)
(defmethod eqn-f ((x symbol)) :symbol)
(defmethod eqn-f (x) :other)

(defgeneric eqn-only (x))
(defmethod eqn-only ((x (eql nil))) :nil)
(defmethod eqn-only ((x (eql t))) :t)

(defgeneric eqn-next (x))
(defmethod eqn-next ((x (eql nil))) (list :nil (call-next-method)))
(defmethod eqn-next (x) :default)

(defun eqn-n (x n) (let ((r nil)) (dotimes (i n r) (setq r (eqn-f x)))))
(defun eqn-n-nil (n) (let ((r nil)) (dotimes (i n r) (setq r (eqn-f nil)))))
(defun eqn-n-t (n) (let ((r nil)) (dotimes (i n r) (setq r (eqn-f t)))))
(defun eqn-n-k (n) (let ((r nil)) (dotimes (i n r) (setq r (eqn-f :k)))))
(defun eqn-n-z (n) (let ((r nil)) (dotimes (i n r) (setq r (eqn-f :z)))))
(defun eqn-misses () (dotcl::%clos-counter 0))
(defun eqn-protocol-customized-p () (plusp (dotcl::%clos-counter 2)))

(deftest clos-eql-nil-t-loose.values
  (list (eqn-f nil) (eqn-f t) (eqn-f :k) (eqn-f :z) (eqn-f 3) (eqn-f "s") (eqn-f 'cl-user::foo)
        (eqn-only nil) (eqn-only t)
        (handler-case (eqn-only :x) (error () :no-applicable))
        (handler-case (eqn-only 3) (error () :no-applicable))
        (eqn-next nil) (eqn-next t))
  (:nil :t :k :symbol :other :other :symbol :nil :t :no-applicable :no-applicable (:nil :default) :default))

(deftest-emitting-only clos-eql-nil-t-loose.sites-do-not-miss
  (flet ((misses-over (fn)
           (funcall fn 100)
           (let ((before (eqn-misses)))
             (funcall fn 500)
             (if (eqn-protocol-customized-p) 0 (- (eqn-misses) before)))))
    (list (misses-over (function eqn-n-nil)) (misses-over (function eqn-n-t))
          (misses-over (function eqn-n-k)) (misses-over (function eqn-n-z))))
  (0 0 0 0))

(deftest clos-eql-nil-t-loose.methods-added-and-removed
  (let ((a (list (eqn-n nil 10) (eqn-n :new 10))))
    (defmethod eqn-f ((x (eql :new))) :new)
    (defmethod eqn-f ((x (eql nil))) :nil2)
    (let ((b (list (eqn-n nil 10) (eqn-n :new 10) (eqn-n t 10))))
      (remove-method #'eqn-f (find-method #'eqn-f nil (list (list 'eql :new))))
      (defmethod eqn-f ((x (eql nil))) :nil)
      (list a b (list (eqn-n nil 10) (eqn-n :new 10)))))
  ((:nil :symbol) (:nil2 :new :t) (:nil :symbol)))
