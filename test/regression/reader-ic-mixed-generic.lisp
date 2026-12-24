;;; A slot reader whose generic function also holds a method of the program's on another class: a call
;;; site reads the slot, and sees every change made to the generic function afterwards.

(defclass rim-a () ((val :initarg :val :accessor rim-val) (other :initform 0 :accessor rim-other)))
(defclass rim-b (rim-a) ())
(defclass rim-void () ())
(defclass rim-c () ((val :initarg :val :accessor rim-val)))
(defmethod rim-val ((v rim-void)) :void)

(defun rim-read (o) (rim-val o))
(defun rim-read-n (o n) (let ((r nil)) (dotimes (i n) (setq r (rim-val o))) r))

(defvar *rim-log* nil)

(deftest reader-ic-mixed-generic.reads-and-repeats
  (let ((a (make-instance 'rim-a :val 11)) (v (make-instance 'rim-void)))
    (list (rim-read a) (rim-read a) (rim-read-n a 50) (rim-read v) (rim-read a) (rim-read-n v 5)))
  (11 11 11 :void 11 :void))

(deftest reader-ic-mixed-generic.other-classes-at-one-call-site
  (let ((a (make-instance 'rim-a :val 1)) (b (make-instance 'rim-b :val 2)) (c (make-instance 'rim-c :val 3))
        (v (make-instance 'rim-void)))
    (loop repeat 3 collect (list (rim-read a) (rim-read b) (rim-read c) (rim-read v))))
  ((1 2 3 :void) (1 2 3 :void) (1 2 3 :void)))

(deftest reader-ic-mixed-generic.unbound-slot
  (let ((a (make-instance 'rim-a)))
    (list (handler-case (rim-read a) (unbound-slot () :unbound))
          (progn (setf (rim-val a) 5) (rim-read a))
          (progn (slot-makunbound a 'val) (handler-case (rim-read a) (unbound-slot () :unbound-again)))))
  (:unbound 5 :unbound-again))

(deftest reader-ic-mixed-generic.methods-added-and-removed-later
  (let ((a (make-instance 'rim-a :val 7)) (m nil))
    (rim-read a) (rim-read a)
    (setf *rim-log* nil)
    (defmethod rim-val :before ((x rim-a)) (push :before *rim-log*))
    (let ((r1 (rim-read a)))
      (setf m (find-method #'rim-val '(:before) (list (find-class 'rim-a))))
      (remove-method #'rim-val m)
      (let ((r2 (rim-read a)))
        (defmethod rim-val :around ((x rim-a)) (list :around (call-next-method)))
        (let ((r3 (rim-read a)))
          (remove-method #'rim-val (find-method #'rim-val '(:around) (list (find-class 'rim-a))))
          (list r1 (reverse *rim-log*) r2 r3 (rim-read a))))))
  (7 (:before) 7 (:around 7) 7))

(deftest reader-ic-mixed-generic.user-method-on-a-subclass
  (let ((a (make-instance 'rim-a :val 7)) (b (make-instance 'rim-b :val 5)))
    (rim-read a) (rim-read a) (rim-read b) (rim-read b)
    (defmethod rim-val ((x rim-b)) (* 2 (slot-value x 'val)))
    (let ((r (list (rim-read a) (rim-read b))))
      (remove-method #'rim-val (find-method #'rim-val '() (list (find-class 'rim-b))))
      (list r (rim-read a) (rim-read b))))
  ((7 10) 7 5))
