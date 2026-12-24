;;; A two-argument generic function with an EQL specializer on one of the arguments runs from its signature cache
;;; without an argument array.

(defclass e2-node () ())
(defclass e2-leaf (e2-node) ())

(defgeneric e2-f (a b))
(defmethod e2-f ((a e2-node) (b e2-node)) :node-node)
(defmethod e2-f ((a e2-leaf) (b e2-node)) (list :leaf-node (call-next-method)))
(defmethod e2-f ((a e2-node) (b (eql :x))) :node-x)
(defmethod e2-f ((a e2-node) (b (eql 7))) :node-7)
(defmethod e2-f ((a (eql :k)) (b e2-node)) :k-node)
(defmethod e2-f (a b) (list :default a b))

(defgeneric e2-only (a b))
(defmethod e2-only ((a e2-node) (b (eql :x))) :only)

(defun e2-hits () (dotcl::%clos-counter 6))
(defun e2-call (a b n) (let ((r nil)) (dotimes (i n r) (setq r (e2-f a b)))))

(defun e2-tag (x) (if (consp x) (list (car x) (if (consp (cdr x)) (e2-tag (cadr x)) (cdr x))) x))

(deftest clos-eql-two-args-loose.values
  (let ((n (make-instance 'e2-node)) (l (make-instance 'e2-leaf)))
    (dotimes (i 3)
      (list (e2-f n :x) (e2-f l n) (e2-f n 7)))
    (list (e2-f n :x) (e2-f n 7) (e2-f n n) (e2-tag (e2-f l n)) (e2-f l :x) (e2-f :k n)
          (car (e2-f :k :x)) (car (e2-f n :y)) (car (e2-f 1 2)) (car (e2-f n 7.0))
          (e2-only n :x) (handler-case (e2-only n :y) (error () :no-applicable))
          (handler-case (e2-only 1 :x) (error () :no-applicable))))
  (:node-x :node-7 :node-node (:leaf-node :node-node) :node-x :k-node
   :default :default :default :default :only :no-applicable :no-applicable))

(deftest-emitting-only clos-eql-two-args-loose.hits-without-the-general-path
  (let ((n (make-instance 'e2-node)) (l (make-instance 'e2-leaf)))
    (e2-call n :x 5) (e2-call n 7 5) (e2-call l n 5)
    (let ((before (e2-hits)))
      (e2-call n :x 1000)
      (list (- (e2-hits) before)
            (progn (setq before (e2-hits)) (e2-call n 7 1000) (- (e2-hits) before)))))
  (1000 1000))

(deftest clos-eql-two-args-loose.methods-added-and-removed
  (let ((n (make-instance 'e2-node)))
    (e2-call n :x 20)
    (defmethod e2-f ((a e2-node) (b (eql :x))) :redefined)
    (let ((during (e2-call n :x 20)))
      (defmethod e2-f :around ((a e2-node) (b (eql :x))) (list :around (call-next-method)))
      (let ((aux (e2-call n :x 20)))
        (remove-method #'e2-f (find-method #'e2-f '(:around) (list (find-class 'e2-node) '(eql :x))))
        (defmethod e2-f ((a e2-node) (b (eql :x))) :node-x)
        (list during aux (e2-call n :x 20)))))
  (:redefined (:around :redefined) :node-x))
