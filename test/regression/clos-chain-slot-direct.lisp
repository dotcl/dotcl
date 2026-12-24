;;; A loose-cache slot whose first method needs the next-method state runs its chain directly, not through a
(require "dotcl-thread")
;;; closure over it. The closure is still there for the other callers; the counter is its calls.

(defclass csd-a () ())
(defclass csd-b (csd-a) ())
(defclass csd-c (csd-b) ())

(defgeneric csd-f (x))
(defmethod csd-f ((x csd-a)) (list :a))
(defmethod csd-f ((x csd-b)) (cons :b (call-next-method)))
(defmethod csd-f ((x csd-c)) (cons :c (call-next-method)))

(defgeneric csd-g (x y))
(defmethod csd-g ((x csd-a) y) (list :a y))
(defmethod csd-g ((x csd-b) y) (cons :b (call-next-method)))
(defmethod csd-g ((x csd-c) y) (cons :c (call-next-method x (list y y))))

(defgeneric csd-n (x))
(defmethod csd-n ((x csd-a)) :base)
(defmethod csd-n ((x csd-b)) (list (next-method-p) (call-next-method)))
(defmethod csd-n ((x csd-c)) (next-method-p))

(defgeneric csd-lonely (x))
(defmethod csd-lonely ((x csd-b)) (if (next-method-p) :has-next (call-next-method)))

(defvar *csd-log* nil)
(defgeneric csd-w (x))
(defmethod csd-w ((x csd-a)) (push :primary *csd-log*) :value)
(defmethod csd-w :around ((x csd-b)) (push :around-in *csd-log*) (prog1 (call-next-method) (push :around-out *csd-log*)))
(defmethod csd-w :before ((x csd-b)) (push :before *csd-log*))
(defmethod csd-w :after ((x csd-b)) (push :after *csd-log*))

(defun csd-closure-calls () (dotcl::%clos-counter 8))
(defun csd-calls (o n) (let ((r nil)) (dotimes (i n r) (setq r (csd-f o)))))
(defun csd-calls2 (o n) (let ((r nil)) (dotimes (i n r) (setq r (csd-g o i)))))
(defun csd-funcalls (o n) (let ((r nil) (f #'csd-f)) (dotimes (i n r) (setq r (funcall f o)))))

(deftest-emitting-only csd.no-closure-calls
  (let ((o (make-instance 'csd-c)))
    (csd-calls o 10) (csd-calls2 o 10) (csd-funcalls o 10)
    (let ((before (csd-closure-calls)))
      (csd-calls o 1000) (csd-calls2 o 1000) (csd-funcalls o 1000)
      (- (csd-closure-calls) before)))
  0)

(deftest csd.values
  (let ((a (make-instance 'csd-a)) (b (make-instance 'csd-b)) (c (make-instance 'csd-c)))
    (csd-calls c 10) (csd-calls2 c 10)
    (list (csd-f a) (csd-f b) (csd-f c) (csd-calls c 50) (csd-funcalls b 50)
          (csd-g c 1) (csd-g b 2) (csd-g a 3)
          (csd-n a) (csd-n b) (csd-n c)
          (csd-w (make-instance 'csd-b))))
  ((:a) (:b :a) (:c :b :a) (:c :b :a) (:b :a)
   (:c :b :a (1 1)) (:b :a 2) (:a 3)
   :base (t :base) t
   :value))

(deftest csd.no-next-method
  (let ((b (make-instance 'csd-b)))
    (dotimes (i 5) (ignore-errors (csd-lonely b)))
    (list (handler-case (csd-lonely b) (error () :no-next-method))
          (handler-case (csd-lonely b) (error () :no-next-method))))
  (:no-next-method :no-next-method))

(deftest csd.method-combination-order
  (let ((b (make-instance 'csd-b)))
    (setq *csd-log* nil)
    (csd-w b) (csd-w b)
    (reverse *csd-log*))
  (:around-in :before :primary :after :around-out :around-in :before :primary :after :around-out))

(defvar *csd-tag* nil)
(defgeneric csd-x (x))
(defmethod csd-x ((x csd-a)) (throw 'csd-out :thrown))
(defmethod csd-x ((x csd-b)) (list :b (call-next-method)))
(defgeneric csd-r (x))
(defmethod csd-r ((x csd-a)) :a)
(defmethod csd-r ((x csd-b)) (block nil (return-from csd-r (list :early (call-next-method)))))

(deftest csd.non-local-exit-through-the-chain
  (let ((b (make-instance 'csd-b)))
    (dotimes (i 10) (catch 'csd-out (csd-x b)) (csd-r b))
    (list (catch 'csd-out (csd-x b)) (catch 'csd-out (csd-x b)) (csd-r b)
          (csd-f (make-instance 'csd-c))))
  (:thrown :thrown (:early :a) (:c :b :a)))

(deftest csd.redefinition-and-removal
  (let ((c (make-instance 'csd-c)))
    (csd-calls c 20)
    (defmethod csd-f ((x csd-c)) (list :new (call-next-method)))
    (let ((during (csd-f c)))
      (defmethod csd-f ((x csd-c)) (cons :c (call-next-method)))
      (list during (csd-f c) (csd-calls c 20))))
  ((:new (:b :a)) (:c :b :a) (:c :b :a)))

(deftest csd.threads
  (let* ((c (make-instance 'csd-c))
         (out (make-array 4 :initial-element nil))
         (threads (loop for k below 4
                        collect (let ((k k))
                                  (dotcl-thread:make-thread
                                   (lambda ()
                                     (setf (aref out k)
                                           (loop repeat 3000 always (equal (csd-f c) '(:c :b :a))))))))))
    (dolist (th threads) (dotcl-thread:thread-join th))
    (coerce out 'list))
  (t t t t))

;;; The state a call-next-method hands to the next body holds the arguments it was called with, up to 8 of them.
(defgeneric csd-m (a b c d e f g h))
(defmethod csd-m ((a csd-a) b c d e f g h) (list a b c d e f g h))
(defmethod csd-m ((a csd-b) b c d e f g h) (cons :b (call-next-method)))
(defmethod csd-m ((a csd-c) b c d e f g h) (cons :c (call-next-method a h g f e d c b)))

(defgeneric csd-m5 (a b c d e))
(defmethod csd-m5 ((a csd-a) b c d e) (list b c d e))
(defmethod csd-m5 ((a csd-b) b c d e) (cons :b (call-next-method)))
(defmethod csd-m5 ((a csd-c) b c d e) (cons :c (call-next-method)))

(defgeneric csd-m4 (a b c d))
(defmethod csd-m4 ((a csd-a) b c d) (list b c d))
(defmethod csd-m4 ((a csd-b) b c d) (cons :b (call-next-method)))
(defmethod csd-m4 ((a csd-c) b c d) (cons :c (call-next-method a d c b)))

(deftest csd.up-to-eight-arguments
  (let ((c (make-instance 'csd-c)) (b (make-instance 'csd-b)))
    (dotimes (i 5) (csd-m c 1 2 3 4 5 6 7) (csd-m5 c 1 2 3 4) (csd-m4 c 1 2 3))
    (list (mapcar (lambda (x) (if (typep x 'csd-a) :obj x)) (csd-m c 1 2 3 4 5 6 7))
          (mapcar (lambda (x) (if (typep x 'csd-a) :obj x)) (csd-m b 1 2 3 4 5 6 7))
          (csd-m5 c 1 2 3 4) (csd-m4 c 1 2 3) (csd-m4 b 1 2 3)))
  ((:c :b :obj 7 6 5 4 3 2 1) (:b :obj 1 2 3 4 5 6 7)
   (:c :b 1 2 3 4) (:c :b 3 2 1) (:b 1 2 3)))
