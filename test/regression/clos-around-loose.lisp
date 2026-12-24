;;; :around methods over a plain primary chain run on the loose-argument path once the
;;; dispatch is cached (the arounds and the primaries form one chain); the answers, the
;;; next-method state and the errors have to be the same as on the array path.

(defclass cal-a () ())
(defclass cal-b (cal-a) ())
(defvar *cal-log* nil)

(defgeneric cal-1 (o))
(defmethod cal-1 ((o cal-a)) (push :p-a *cal-log*) :a)
(defmethod cal-1 ((o cal-b)) (push :p-b *cal-log*) (list :b (call-next-method)))
(defmethod cal-1 :around ((o cal-a)) (push :ar-a *cal-log*) (list :ar-a (call-next-method)))
(defmethod cal-1 :around ((o cal-b)) (push :ar-b *cal-log*) (list :ar-b (next-method-p) (call-next-method)))

(defgeneric cal-2 (o x))
(defmethod cal-2 ((o cal-a) x) (list :p x))
(defmethod cal-2 :around ((o cal-a) x) (list :ar (call-next-method o (+ x 1))))

(defgeneric cal-3 (o x y))
(defmethod cal-3 ((o cal-a) x y) (list :p x y))
(defmethod cal-3 :around ((o cal-a) x y) (if (eql x 0) :skipped (call-next-method)))

(defgeneric cal-4 (o x y z))
(defmethod cal-4 ((o cal-a) x y z) (list :p x y z))
(defmethod cal-4 :around ((o cal-a) x y z) (list :ar (call-next-method)))

(defgeneric cal-k (o &key k))
(defmethod cal-k ((o cal-a) &key k) (list :p k))
(defmethod cal-k :around ((o cal-a) &key k) (list :ar k (call-next-method)))

(defgeneric cal-ba (o))
(defmethod cal-ba ((o cal-a)) :p)
(defmethod cal-ba :before ((o cal-a)) (push :before *cal-log*))
(defmethod cal-ba :after ((o cal-a)) (push :after *cal-log*))
(defmethod cal-ba :around ((o cal-a)) (push :around *cal-log*) (call-next-method))

(defgeneric cal-last (o))
(defmethod cal-last ((o cal-a)) (call-next-method))
(defmethod cal-last :around ((o cal-a)) (call-next-method))

(defun %cal-warm (thunk) (dotimes (i 4) (funcall thunk)) (funcall thunk))

(deftest clos-around-loose.chain-and-order
  (let ((a (make-instance 'cal-a)) (b (make-instance 'cal-b)))
    (setq *cal-log* nil)
    (%cal-warm (lambda () (cal-1 a) (cal-1 b)))
    (setq *cal-log* nil)
    (list (cal-1 a) (reverse *cal-log*)
          (progn (setq *cal-log* nil) (cal-1 b))
          (reverse *cal-log*)))
  ((:ar-a :a) (:ar-a :p-a)
   (:ar-b t (:ar-a (:b :a))) (:ar-b :ar-a :p-b :p-a)))

(deftest clos-around-loose.argument-counts
  (let ((a (make-instance 'cal-a)))
    (%cal-warm (lambda () (cal-2 a 1) (cal-3 a 1 2) (cal-3 a 0 2) (cal-4 a 1 2 3)))
    (list (cal-2 a 1) (cal-3 a 1 2) (cal-3 a 0 2) (cal-4 a 1 2 3)))
  ((:ar (:p 2)) (:p 1 2) :skipped (:ar (:p 1 2 3))))

(deftest clos-around-loose.keywords
  (let ((a (make-instance 'cal-a)))
    (%cal-warm (lambda () (cal-k a :k 1)))
    (list (cal-k a :k 1) (cal-k a)
          (handler-case (cal-k a :z 1) (error () :error))))
  ((:ar 1 (:p 1)) (:ar nil (:p nil)) :error))

(deftest clos-around-loose.before-after-still-combined
  (let ((a (make-instance 'cal-a)))
    (%cal-warm (lambda () (cal-ba a)))
    (setq *cal-log* nil)
    (list (cal-ba a) (reverse *cal-log*)))
  (:p (:around :before :after)))

(deftest clos-around-loose.no-next-method-after-warmup
  (let ((a (make-instance 'cal-a)))
    (%cal-warm (lambda () (handler-case (cal-last a) (error () nil))))
    (handler-case (cal-last a) (error () :error)))
  :error)
