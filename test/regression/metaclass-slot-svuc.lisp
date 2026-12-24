;;; A SLOT-VALUE-USING-CLASS method on a metaclass applies to the slots that
;;; metaclass adds to its class metaobjects: SLOT-VALUE and an accessor of such
;;; a slot go through it, as they do for an ordinary instance.

(defclass msv-meta (standard-class) ())
(defmethod dotcl-mop:validate-superclass ((a msv-meta) (b standard-class)) t)
(defclass msv-esd (dotcl-mop:standard-effective-slot-definition) ())
(defmethod dotcl-mop:effective-slot-definition-class ((c msv-meta) &rest r)
  (declare (ignore r))
  (find-class 'msv-esd))
(defmethod dotcl-mop:slot-value-using-class ((c msv-meta) o (s msv-esd))
  (let ((v (call-next-method))) (if (consp v) (car v) v)))
(defmethod (setf dotcl-mop:slot-value-using-class) (v (c msv-meta) o (s msv-esd))
  (call-next-method (if (eq s :none) v (list v)) c o s))
(defclass msv-class (standard-class)
  ((info :initform 9 :accessor msv-class-info))
  (:metaclass msv-meta))
(defmethod dotcl-mop:validate-superclass ((a msv-class) (b standard-class)) t)

(defvar *msv-c*
  (make-instance 'msv-class :name 'msv-zz
                 :direct-superclasses (list (find-class 'standard-object))))

(deftest metaclass-slot-svuc.slot-value
  (slot-value *msv-c* 'info) 9)

(deftest metaclass-slot-svuc.accessor
  (msv-class-info *msv-c*) 9)

(deftest metaclass-slot-svuc.setf-from-initform
  (let ((raw (dotcl-mop:standard-instance-access
              *msv-c* (dotcl-mop:slot-definition-location
                       (find 'info (dotcl-mop:class-slots (class-of *msv-c*))
                             :key #'dotcl-mop:slot-definition-name)))))
    raw)
  (9))

(deftest metaclass-slot-svuc.setf-slot-value
  (progn (setf (slot-value *msv-c* 'info) 4)
         (list (slot-value *msv-c* 'info)
               (dotcl-mop:standard-instance-access
                *msv-c* (dotcl-mop:slot-definition-location
                         (find 'info (dotcl-mop:class-slots (class-of *msv-c*))
                               :key #'dotcl-mop:slot-definition-name)))))
  (4 (4)))

;;; The same for a slot definition metaobject of a slot-definition class that adds a slot.

(defclass msd-esd (dotcl-mop:standard-effective-slot-definition)
  ((extra :initform 3 :accessor msd-extra)))
(defclass msd-meta (standard-class) ())
(defmethod dotcl-mop:validate-superclass ((a msd-meta) (b standard-class)) t)
(defmethod dotcl-mop:effective-slot-definition-class ((c msd-meta) &rest r)
  (declare (ignore r))
  (find-class 'msd-esd))
(defmethod dotcl-mop:slot-value-using-class
    ((c (eql (find-class 'msd-esd))) o (s dotcl-mop:standard-effective-slot-definition))
  (let ((v (call-next-method))) (if (consp v) (car v) v)))
(defmethod (setf dotcl-mop:slot-value-using-class)
    (v (c (eql (find-class 'msd-esd))) o (s dotcl-mop:standard-effective-slot-definition))
  (call-next-method (list v) c o s))
(defclass msd-obj () ((a :initform 1)) (:metaclass msd-meta))

(deftest metaclass-slot-svuc.slotd-initform-and-reader
  (let ((sd (first (dotcl-mop:class-slots (find-class 'msd-obj)))))
    (list (msd-extra sd)
          (progn (setf (msd-extra sd) 8) (msd-extra sd))))
  (3 8))

;;; SLOT-BOUNDP and SLOT-MAKUNBOUND on those slots go through their *-USING-CLASS functions.

(defvar *msv-log* '())
(defmethod dotcl-mop:slot-boundp-using-class :before ((c msv-meta) o (s msv-esd))
  (push :boundp *msv-log*))
(defmethod dotcl-mop:slot-makunbound-using-class :before ((c msv-meta) o (s msv-esd))
  (push :makunbound *msv-log*))

(deftest metaclass-slot-svuc.boundp-makunbound
  (let ((*msv-log* '()))
    (let* ((b1 (slot-boundp *msv-c* 'info))
           (u (progn (slot-makunbound *msv-c* 'info) (slot-boundp *msv-c* 'info))))
      (setf (slot-value *msv-c* 'info) 1)
      (list (and b1 t) u (slot-boundp *msv-c* 'info) (reverse *msv-log*))))
  (t nil t (:boundp :makunbound :boundp :boundp)))
