;;; An effective slot definition of a custom class is made as if by MAKE-INSTANCE: the
;;; class's INITIALIZE-INSTANCE methods run for it with the slot's initargs, as for a direct
;;; slot definition. cl-avro binds a slot of its field class in an :AROUND method that
;;; is the only place the slot is set; the effective field then had it unbound.

(defvar *esi-calls* nil)
(defclass esi-fld (dotcl-mop:standard-direct-slot-definition)
  ((aliases :initarg :aliases :reader esi-aliases)))
(defclass esi-efld (esi-fld dotcl-mop:standard-effective-slot-definition) ())
(defmethod initialize-instance :around ((i esi-fld) &rest initargs &key (aliases nil aliasesp))
  (push (type-of i) *esi-calls*)
  (setf (getf initargs :aliases) (if aliasesp aliases :none))
  (apply #'call-next-method i initargs))
(defclass esi-mc (standard-class) ())
(defmethod dotcl-mop:validate-superclass ((a esi-mc) (b standard-class)) t)
(defmethod dotcl-mop:direct-slot-definition-class ((c esi-mc) &key) (find-class 'esi-fld))
(defmethod dotcl-mop:effective-slot-definition-class ((c esi-mc) &key) (find-class 'esi-efld))
(defclass esi-rec () ((x :initarg :x)) (:metaclass esi-mc))

(deftest effective-slotd-initialize-instance.runs-around-method
  (progn (make-instance 'esi-rec)
         (let ((es (find 'x (dotcl-mop:class-slots (find-class 'esi-rec))
                         :key #'dotcl-mop:slot-definition-name)))
           (list (type-of es) (slot-boundp es 'aliases) (esi-aliases es)
                 (reverse *esi-calls*))))
  (esi-efld t :none (esi-fld esi-efld)))
