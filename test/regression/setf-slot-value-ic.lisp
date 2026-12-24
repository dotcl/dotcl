;;; (setf (slot-value obj 'name) v) at a call site with a quoted slot name stores through a per-site cache of the
;;; slot index (as SLOT-VALUE does for reads). The cache is keyed on the instance's layout and the method epoch, so a
;;; class redefined after the site was warmed (slots reordered, added, removed), an instance of another class or a
;;; changed class, a class slot, a metaclass that defines (SETF SLOT-VALUE-USING-CLASS) and another thread redefining
;;; the class while the site writes, must all find the slot again.

(require "dotcl-thread")

(defclass ssi-a () ((a :initarg :a :initform 1) (b :initarg :b :initform 2)))
(defun ssi-set-a (o v) (setf (slot-value o 'a) v))
(defun ssi-set-b (o v) (setf (slot-value o 'b) v))
(defun ssi-get-a (o) (slot-value o 'a))
(defun ssi-get-b (o) (slot-value o 'b))

(deftest setf-slot-value-ic.plain-values-and-return
  (let ((o (make-instance 'ssi-a)))
    (dotimes (i 5) (ssi-set-a o i))
    (list (ssi-set-a o 10) (ssi-get-a o) (ssi-get-b o) (ssi-set-b o :x) (ssi-get-b o) (ssi-get-a o)))
  (10 10 2 :x :x 10))

(deftest setf-slot-value-ic.redefinition-reordering-slots
  ;; warm the sites on the old shape, then swap the order of the slots, then add and remove slots
  (let ((o (make-instance 'ssi-a :a 'a1 :b 'b1)) (log '()))
    (dotimes (i 4) (ssi-set-a o i) (ssi-set-b o (* 10 i)))
    (eval '(defclass ssi-a () ((b :initarg :b :initform 2) (a :initarg :a :initform 1))))
    (ssi-set-a o 'new-a)
    (push (list (ssi-get-a o) (ssi-get-b o)) log)
    (ssi-set-b o 'new-b)
    (push (list (ssi-get-a o) (ssi-get-b o)) log)
    (let ((fresh (make-instance 'ssi-a)))
      (ssi-set-a fresh 7) (ssi-set-b fresh 8)
      (push (list (ssi-get-a fresh) (ssi-get-b fresh)) log))
    (eval '(defclass ssi-a () ((c :initform 0) (a :initarg :a :initform 1) (b :initarg :b :initform 2) (d :initform 4))))
    (ssi-set-a o 'again-a) (ssi-set-b o 'again-b)
    (push (list (ssi-get-a o) (ssi-get-b o) (slot-value o 'c) (slot-value o 'd)) log)
    (eval '(defclass ssi-a () ((b :initarg :b :initform 2))))
    (push (ssi-set-b o 'only-b) log)
    (push (handler-case (progn (ssi-set-a o 1) :no-error) (error () :error)) log)
    (eval '(defclass ssi-a () ((a :initarg :a :initform 1) (b :initarg :b :initform 2))))
    (ssi-set-a o 'last-a)
    (push (ssi-get-a o) log)
    (nreverse log))
  ((new-a 30) (new-a new-b) (7 8) (again-a again-b 0 4) only-b :error last-a))

(defclass ssi-unb () ((x) (y :initform 5)))
(defun ssi-set-x (o v) (setf (slot-value o 'x) v))

(deftest setf-slot-value-ic.unbound-slot
  (let ((o (make-instance 'ssi-unb)) (p (make-instance 'ssi-unb)))
    (let ((before (slot-boundp o 'x)))
      (ssi-set-x o 1) (ssi-set-x p 2) (ssi-set-x o 3)
      (list before (slot-boundp o 'x) (slot-value o 'x) (slot-value p 'x) (slot-value o 'y))))
  (nil t 3 2 5))

(defclass ssi-cls () ((cnt :allocation :class :initform 0) (own :initform 1)))
(defun ssi-set-cnt (o v) (setf (slot-value o 'cnt) v))
(defun ssi-set-own (o v) (setf (slot-value o 'own) v))

(deftest setf-slot-value-ic.class-allocated-slot
  (let ((o (make-instance 'ssi-cls)) (p (make-instance 'ssi-cls)))
    (dotimes (i 3) (ssi-set-own o i) (ssi-set-cnt o i))
    (ssi-set-cnt p 99)
    (list (slot-value o 'cnt) (slot-value p 'cnt) (slot-value o 'own) (slot-value p 'own)))
  (99 99 2 1))

(deftest setf-slot-value-ic.one-site-many-classes-and-change-class
  (let ((a (make-instance 'ssi-a)) (u (make-instance 'ssi-unb)) (c (make-instance 'ssi-cls)))
    (flet ((site (o v) (setf (slot-value o 'x) v)))
      (defclass ssi-x1 () ((x :initform 1)))
      (defclass ssi-x2 () ((y :initform 0) (x :initform 2)))
      (let ((o1 (make-instance 'ssi-x1)) (o2 (make-instance 'ssi-x2)))
        (site o1 :one) (site o2 :two) (site o1 :one-b) (site u :unb)
        (let ((r1 (list (slot-value o1 'x) (slot-value o2 'x) (slot-value u 'x))))
          (change-class o1 'ssi-x2)
          (site o1 :after-change)
          (list r1 (slot-value o1 'x) (slot-value o1 'y)
                (handler-case (progn (site a 1) :no-error) (error () :error))
                (handler-case (progn (site c 1) :no-error) (error () :error)))))))
  ((:one-b :two :unb) :after-change 0 :error :error))

;;; A metaclass that defines (SETF SLOT-VALUE-USING-CLASS) after the site was warmed on an instance of
;;; a class of it: the next write goes through the method.
(defclass ssi-meta (standard-class) ())
(defmethod dotcl-mop:validate-superclass ((a ssi-meta) (b standard-class)) t)
(defclass ssi-mc () ((m :initform 0)) (:metaclass ssi-meta))
(defvar *ssi-log* '())
(defun ssi-set-m (o v) (setf (slot-value o 'm) v))

(deftest setf-slot-value-ic.slot-value-using-class-protocol
  (let ((o (make-instance 'ssi-mc)))
    (dotimes (i 5) (ssi-set-m o i))
    (let ((before (slot-value o 'm)))
      (eval '(defmethod (setf dotcl-mop:slot-value-using-class) :before (v (c ssi-meta) o s)
              (declare (ignore c o s))
              (push v *ssi-log*)))
      (ssi-set-m o 100) (ssi-set-m o 200)
      (list before (slot-value o 'm) (reverse *ssi-log*))))
  (4 200 (100 200)))

;;; Eight threads write through the sites while the class is redefined with its slots in another order.
;;; Nothing may signal an error, and once the redefinitions have stopped every thread's next write through
;;; the (by then stale) site must land in the right slot of its own instance. (A read made WHILE the class
;;; is being redefined can still see a value that is not the last one written, with or without the cache,
;;; because an instance is brought up to date lazily; that is not asserted.)
(defclass ssi-t () ((a :initform 0) (b :initform 7)))
(defun ssi-t-set-a (o v) (setf (slot-value o 'a) v))
(defun ssi-t-set-b (o v) (setf (slot-value o 'b) v))

(deftest-emitting-only setf-slot-value-ic.threads-write-while-the-class-is-redefined
  (let* ((stop nil)
         (workers
           (loop for i below 8
                 collect (let ((i i))
                           (dotcl-thread:make-thread
                            (lambda ()
                              (let ((errors 0) (n 0) (o (make-instance 'ssi-t)))
                                (loop until stop
                                      do (handler-case
                                             (let ((v (+ (* 1000 i) (mod (incf n) 997))))
                                               (ssi-t-set-a o v)
                                               (ssi-t-set-b o (- v))
                                               (slot-value o 'a) (slot-value o 'b))
                                           (error () (incf errors))))
                                (ssi-t-set-a o (+ 5 i)) (ssi-t-set-b o (- (+ 5 i)))
                                (list errors n (slot-value o 'a) (slot-value o 'b))))))))
         (redefs 0))
    (dotimes (k 120)
      (eval (if (evenp k)
                '(defclass ssi-t () ((b :initform 7) (a :initform 0)))
                '(defclass ssi-t () ((a :initform 0) (extra :initform 1) (b :initform 7)))))
      (incf redefs)
      (sleep 0.001))
    (setf stop t)
    (let ((results (mapcar #'dotcl-thread:thread-join workers)))
      (list redefs
            (reduce #'+ results :key #'first)
            (every (lambda (r) (> (second r) 0)) results)
            (loop for r in results for i from 0
                  always (and (eql (third r) (+ 5 i)) (eql (fourth r) (- (+ 5 i))))))))
  (120 0 t t))

(defun ssi-sil-of (name)
  (let ((dotcl:*save-sil* t))
    (eval `(defun ,name (o v) (setf (slot-value o 'a) v)))
    (with-output-to-string (*standard-output*) (disassemble name))))

(deftest setf-slot-value-ic.sil-uses-the-site-cache
  (let ((s (ssi-sil-of 'ssi-sil-probe)))
    ;; An interpreting or emit-free run keeps no SIL to read: nothing to look at there.
    (if (null (search "; disassembly for" s))
        (list t t)
        (list (and (search "slot-value-set-ic" s) t) (null (search "Runtime.SetSlotValue" s)))))
  (t t))
