;;; STANDARD-INSTANCE-ACCESS answers DOTCL-MOP:UNBOUND-SLOT-MARKER for an unbound slot,
;;; and writing the marker makes the slot unbound again.

(defclass usm-obj () ((a :initarg :a) (b :initform 2)))

(defun usm-loc (name)
  (dotcl-mop:slot-definition-location
   (find name (dotcl-mop:class-slots (find-class 'usm-obj))
         :key #'dotcl-mop:slot-definition-name)))

(deftest unbound-slot-marker.read-unbound
  (let ((o (make-instance 'usm-obj)))
    (eq (dotcl-mop:standard-instance-access o (usm-loc 'a))
        (dotcl-mop:unbound-slot-marker)))
  t)

(deftest unbound-slot-marker.read-bound
  (dotcl-mop:standard-instance-access (make-instance 'usm-obj) (usm-loc 'b))
  2)

(deftest unbound-slot-marker.write-marker-unbinds
  (let ((o (make-instance 'usm-obj :a 1)))
    (setf (dotcl-mop:standard-instance-access o (usm-loc 'a)) (dotcl-mop:unbound-slot-marker))
    (slot-boundp o 'a))
  nil)

(defclass usm-meta (standard-class) ((extra :accessor usm-meta-extra)))
(defmethod dotcl-mop:validate-superclass ((a usm-meta) (b standard-class)) t)
(defclass usm-meta-obj () () (:metaclass usm-meta))

(deftest unbound-slot-marker.class-metaobject-slot
  (let ((loc (dotcl-mop:slot-definition-location
              (find 'extra (dotcl-mop:class-slots (find-class 'usm-meta))
                    :key #'dotcl-mop:slot-definition-name)))
        (c (find-class 'usm-meta-obj)))
    (list (eq (dotcl-mop:standard-instance-access c loc) (dotcl-mop:unbound-slot-marker))
          (progn (setf (dotcl-mop:standard-instance-access c loc) 5)
                 (dotcl-mop:standard-instance-access c loc))
          (progn (setf (dotcl-mop:standard-instance-access c loc) (dotcl-mop:unbound-slot-marker))
                 (slot-boundp c 'extra))))
  (t 5 nil))
