;;; A slot a metaclass declares with :ALLOCATION :CLASS is one slot for every class that has that
;;; metaclass, and for the classes of its subclasses (CLHS 7.5.3). It used to be kept per class
;;; object, so a value set through one class was unbound in the next (slot-extra-options keeps
;;; its options this way).

(defclass mcs-meta (standard-class)
  ((shared :allocation :class :accessor mcs-shared)
   (own :initform :own :accessor mcs-own)))
(defmethod dotcl-mop:validate-superclass ((a mcs-meta) (b standard-class)) t)
(defclass mcs-meta2 (mcs-meta) ())
(defmethod dotcl-mop:validate-superclass ((a mcs-meta2) (b standard-class)) t)

(defclass mcs-k1 () () (:metaclass mcs-meta))
(defclass mcs-k2 () () (:metaclass mcs-meta))
(defclass mcs-k3 () () (:metaclass mcs-meta2))

(deftest metaclass-class-allocated-slot.unbound-at-first
  (list (slot-boundp (find-class 'mcs-k1) 'shared) (slot-boundp (find-class 'mcs-k3) 'shared))
  (nil nil))

(deftest metaclass-class-allocated-slot.shared-between-classes
  (progn (setf (mcs-shared (find-class 'mcs-k1)) 7)
         (list (mcs-shared (find-class 'mcs-k2)) (mcs-shared (find-class 'mcs-k3))
               (slot-boundp (find-class 'mcs-k2) 'shared)))
  (7 7 t))

(deftest metaclass-class-allocated-slot.set-through-subclass-metaclass
  (progn (setf (slot-value (find-class 'mcs-k3) 'shared) 11)
         (list (mcs-shared (find-class 'mcs-k1)) (mcs-shared (find-class 'mcs-k2))))
  (11 11))

(deftest metaclass-class-allocated-slot.instance-slot-stays-per-class
  (progn (setf (mcs-own (find-class 'mcs-k1)) :changed)
         (list (mcs-own (find-class 'mcs-k1)) (mcs-own (find-class 'mcs-k2))))
  (:changed :own))

(deftest metaclass-class-allocated-slot.makunbound
  (progn (slot-makunbound (find-class 'mcs-k2) 'shared)
         (list (slot-boundp (find-class 'mcs-k1) 'shared) (slot-boundp (find-class 'mcs-k3) 'shared)))
  (nil nil))
