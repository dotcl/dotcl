;;; SLOT-BOUNDP with a quoted slot name reads the slot vector through the per-site cache of SLOT-VALUE.

(defclass sbc-a () ((x :initarg :x) (y :initarg :y) (z :initform 3)))
(defclass sbc-b (sbc-a) ((w :initarg :w)))
(defclass sbc-c () ((y :initarg :y) (x :initarg :x)))
(defclass sbc-d () ((x :allocation :class :initform 5)))

(defun sbc-x (o) (slot-boundp o 'x))
(defun sbc-n (o n) (let ((r nil)) (dotimes (i n r) (setq r (slot-boundp o 'y)))))
(defun sbc-pushes () (dotcl::%slot-cache-pushes nil))

(deftest clos-slot-boundp-cache.values
  (list (sbc-x (make-instance 'sbc-a :x 1)) (sbc-x (make-instance 'sbc-a))
        (sbc-x (make-instance 'sbc-b :x nil)) (sbc-x (make-instance 'sbc-c)) (sbc-x (make-instance 'sbc-c :x 2))
        (sbc-x (make-instance 'sbc-d)))
  (t nil t nil t t))

(deftest clos-slot-boundp-cache.unbound-and-makunbound
  (let ((o (make-instance 'sbc-a :x 1)))
    (list (sbc-x o) (progn (slot-makunbound o 'x) (sbc-x o)) (progn (setf (slot-value o 'x) 7) (sbc-x o))
          (progn (slot-makunbound o 'x) (slot-boundp o 'x))))
  (t nil t nil))

(deftest-emitting-only clos-slot-boundp-cache.one-push-per-class
  (let ((objs (list (make-instance 'sbc-a :y 1) (make-instance 'sbc-b :y 1) (make-instance 'sbc-c :y 1)))
        (before (sbc-pushes)))
    (dotimes (i 100) (dolist (o objs) (sbc-x o)) (dolist (o objs) (sbc-n o 10)))
    (- (sbc-pushes) before))
  3)

(deftest clos-slot-boundp-cache.class-redefined
  (let ((o (make-instance 'sbc-a :x 1)))
    (dotimes (i 10) (sbc-x o))
    (defclass sbc-a () ((pad) (x :initarg :x) (y :initarg :y) (z :initform 3)))
    (list (sbc-x o) (sbc-x (make-instance 'sbc-a)) (sbc-x (make-instance 'sbc-a :x 1))))
  (t nil t))

(deftest clos-slot-boundp-cache.missing-slot-and-non-instance
  (list (handler-case (slot-boundp (make-instance 'sbc-c) 'w) (error () :error))
        (handler-case (sbc-x 3) (error () :error)))
  (:error :error))

(defclass sbc-meta (standard-class) ())
(defclass sbc-m () ((x :initarg :x)) (:metaclass sbc-meta))

(deftest clos-slot-boundp-cache.slot-boundp-using-class-is-consulted
  (let ((plain (make-instance 'sbc-m)))
    (dotimes (i 10) (sbc-x (make-instance 'sbc-a)))
    (let ((before (sbc-x plain)))
      (defmethod slot-boundp-using-class ((c sbc-meta) o slot) (declare (ignore o slot)) :custom)
      (prog1 (list before (sbc-x plain) (sbc-x (make-instance 'sbc-a :x 1)))
        (remove-method #'slot-boundp-using-class
                       (find-method #'slot-boundp-using-class nil (list (find-class 'sbc-meta) t t))))))
  (nil t t))
