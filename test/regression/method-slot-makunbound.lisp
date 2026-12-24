;;; SLOT-MAKUNBOUND on a method object whose method class adds a slot (as SLOT-BOUNDP and
;;; SLOT-VALUE already work): the slot becomes unbound and nothing else changes.

(defclass msm-method (standard-method) ((mtag :initform :m0 :accessor msm-tag) (other :initform :o :accessor msm-other)))
(defgeneric msm-gf (x) (:method-class msm-method))
(defmethod msm-gf ((x integer)) x)

(deftest method-slot-makunbound.makes-the-slot-unbound
  (let ((m (first (dotcl-mop:generic-function-methods #'msm-gf))))
    (list (slot-boundp m 'mtag) (msm-tag m)
          (progn (slot-makunbound m 'mtag) (slot-boundp m 'mtag))
          (slot-boundp m 'other) (msm-other m)
          (handler-case (msm-tag m) (unbound-slot () :unbound))
          (progn (setf (msm-tag m) :again) (msm-tag m))))
  (t :m0 nil t :o :unbound :again))

(deftest method-slot-makunbound.returns-the-method
  (let ((m (first (dotcl-mop:generic-function-methods #'msm-gf))))
    (eq m (slot-makunbound m 'other)))
  t)
