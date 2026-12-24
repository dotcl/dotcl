;;; MAKE-INSTANCE on a plain class fills the slots with literal initforms from one template, then lets the
;;; initargs overwrite their slots; of two keys for one slot the first still wins, a supplied initarg stops
;;; its slot's initform (literal or computed) from running, and a computed initform runs once per instance.

(require "dotcl-thread")
(defvar *cpt-runs* 0)
(defclass cpt-a ()
  ((a :initarg :a :initarg :a2 :initform 10 :reader cpt-a-a)
   (b :initarg :b :initform nil :reader cpt-a-b)
   (c :initarg :c :initform (progn (incf *cpt-runs*) :computed) :reader cpt-a-c)
   (d :initarg :d :initform "lit" :reader cpt-a-d)
   (e :initarg :e :reader cpt-a-e)
   (f :initarg :f :initform 6 :reader cpt-a-f)
   (g :initarg :g :initform 7 :reader cpt-a-g)))
(defclass cpt-b ()
  ((x :initarg :x :initform (incf *cpt-runs*))
   (y :initarg :y :initform (incf *cpt-runs*))))

(defun cpt-slots (o)
  (mapcar (lambda (s) (if (slot-boundp o s) (slot-value o s) :unbound)) '(a b c d e f g)))

(deftest ctor-plan-template.defaults
  (progn (setf *cpt-runs* 0)
         (list (cpt-slots (make-instance 'cpt-a)) *cpt-runs*))
  ((10 nil :computed "lit" :unbound 6 7) 1))

(deftest ctor-plan-template.overrides
  (progn (setf *cpt-runs* 0)
         (list (cpt-slots (make-instance 'cpt-a :a 1 :c 3 :e 5))
               (cpt-slots (make-instance 'cpt-a :b 2 :d nil))
               *cpt-runs*))
  ((1 nil 3 "lit" 5 6 7) (10 2 :computed nil :unbound 6 7) 1))

(deftest ctor-plan-template.first-key-wins
  (list (cpt-a-a (make-instance 'cpt-a :a 1 :a2 2))
        (cpt-a-a (make-instance 'cpt-a :a2 2 :a 1))
        (cpt-a-a (make-instance 'cpt-a :a 1 :a 2 :a 3))
        (cpt-a-b (make-instance 'cpt-a :b 1 :b 2)))
  (1 2 1 1))

(deftest ctor-plan-template.many-keys
  (let ((args (list :a 1 :b 2 :c 3 :d 4 :e 5 :f 6 :g 7 :a 8 :b 9)))
    (loop repeat 3
          collect (cpt-slots (apply #'make-instance 'cpt-a args))))
  ((1 2 3 4 5 6 7) (1 2 3 4 5 6 7) (1 2 3 4 5 6 7)))

(deftest ctor-plan-template.computed-once-each
  (progn (setf *cpt-runs* 0)
         (let ((o (make-instance 'cpt-b :x 0)))
           (list (slot-value o 'x) (slot-value o 'y) *cpt-runs*
                 (progn (make-instance 'cpt-b) *cpt-runs*))))
  (0 1 1 3))

(deftest ctor-plan-template.instances-independent
  (let ((o1 (make-instance 'cpt-a)) (o2 (make-instance 'cpt-a)))
    (setf (slot-value o1 'b) :changed)
    (list (cpt-a-b o1) (cpt-a-b o2)))
  (:changed nil))

;;; Boundaries: class-allocated slots, :after / :around, :default-initargs, change-class,
;;; reinitialize-instance, typed slots, redefinition between instances, side-effect order.
(defvar *cpt-log* nil)
(defclass cpt-c ()
  ((shared :allocation :class :initform 100 :reader cpt-c-shared)
   (own :initarg :own :initform 1 :reader cpt-c-own)
   (u :initarg :u :reader cpt-c-u)
   (n :initarg :n :initform 0 :type fixnum :reader cpt-c-n)))
(deftest ctor-plan-template.class-and-unbound
  (let ((o (make-instance 'cpt-c)) (p (make-instance 'cpt-c :own 2 :u 3)))
    (list (cpt-c-shared o) (cpt-c-own o) (slot-boundp o 'u) (cpt-c-own p) (cpt-c-u p) (cpt-c-shared p)
          (progn (setf (slot-value o 'shared) 5) (cpt-c-shared p))))
  (100 1 nil 2 3 100 5))

(deftest ctor-plan-template.slot-type
  (list (cpt-c-n (make-instance 'cpt-c :n 4)) (cpt-c-n (make-instance 'cpt-c)))
  (4 0))

(defclass cpt-d ()
  ((p :initarg :p :initform 1 :reader cpt-d-p)
   (q :initform (progn (push :q *cpt-log*) 2) :reader cpt-d-q)
   (r :initform 3 :reader cpt-d-r)
   (s :initform (progn (push :s *cpt-log*) 4) :reader cpt-d-s)))
(deftest ctor-plan-template.initform-order
  (progn (setf *cpt-log* nil)
         (make-instance 'cpt-d :p 9)
         (reverse *cpt-log*))
  (:q :s))

(defclass cpt-e () ((v :initarg :v :initform 1 :reader cpt-e-v) (w :initform 2 :reader cpt-e-w)))
(defclass cpt-e-after (cpt-e) ())
(defmethod initialize-instance :after ((o cpt-e-after) &key) (push (list :after (cpt-e-v o)) *cpt-log*))
(defclass cpt-e-around (cpt-e) ())
(defmethod initialize-instance :around ((o cpt-e-around) &key) (push :around *cpt-log*) (call-next-method))
(defclass cpt-e-defarg (cpt-e) () (:default-initargs :v 77))
(deftest ctor-plan-template.methods-and-default-initargs
  (progn (setf *cpt-log* nil)
         (list (cpt-e-v (make-instance 'cpt-e-after)) (cpt-e-v (make-instance 'cpt-e-after :v 5))
               (cpt-e-w (make-instance 'cpt-e-around)) (cpt-e-v (make-instance 'cpt-e-defarg))
               (cpt-e-v (make-instance 'cpt-e-defarg :v 3)) (reverse *cpt-log*)))
  (1 5 2 77 3 ((:after 1) (:after 5) :around)))

(deftest ctor-plan-template.change-class-reinitialize
  (let ((o (make-instance 'cpt-e :v 4)))
    (reinitialize-instance o :v 8)
    (let ((v1 (cpt-e-v o)))
      (change-class o 'cpt-e-defarg)
      (list v1 (cpt-e-v o) (cpt-e-w o) (cpt-e-v (make-instance 'cpt-e)))))
  (8 8 2 1))

(defclass cpt-f () ((a :initarg :a :initform 1 :reader cpt-f-a)))
(deftest ctor-plan-template.redefinition
  (let ((o1 (make-instance 'cpt-f :a 5)))
    (eval '(defclass cpt-f () ((a :initarg :a :initform 10 :reader cpt-f-a) (b :initarg :b :initform 20 :reader cpt-f-b))))
    (let ((o2 (make-instance 'cpt-f)) (o3 (make-instance 'cpt-f :b 2)))
      (list (cpt-f-a o1) (cpt-f-b o1) (cpt-f-a o2) (cpt-f-b o2) (cpt-f-a o3) (cpt-f-b o3))))
  (5 20 10 20 10 2))

(deftest ctor-plan-template.redefinition-concurrent
  (let ((stop nil) (bad 0))
    (let ((th (dotcl-thread:make-thread (lambda ()
                (loop until stop
                      do (let ((o (make-instance 'cpt-g :a 3)))
                           (unless (eql (slot-value o 'a) 3) (incf bad))))))))
      (dotimes (i 20)
        (eval '(defclass cpt-g () ((a :initarg :a :initform 1))))
        (eval '(defclass cpt-g () ((a :initarg :a :initform 1) (b :initform 20)))))
      (setf stop t)
      (dotcl-thread:thread-join th))
    bad)
  0)
