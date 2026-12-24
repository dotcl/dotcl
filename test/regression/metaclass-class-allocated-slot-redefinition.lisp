;;; What happens to the shared value of a metaclass's :ALLOCATION :CLASS slot when a class that
;;; uses the metaclass is redefined or reinitialized, and when the metaclass itself is redefined:
;;; nothing (as on SBCL). A new initform on the shared slot is only used where the slot is unbound.

(defclass mcr-meta (standard-class)
  ((sh :allocation :class :accessor mcr-sh)
   (own :initform :o :accessor mcr-own)))
(defmethod dotcl-mop:validate-superclass ((a mcr-meta) (b standard-class)) t)
(defclass mcr-k1 () () (:metaclass mcr-meta))
(defclass mcr-k2 () () (:metaclass mcr-meta))
(setf (mcr-sh (find-class 'mcr-k1)) 5)

(deftest metaclass-class-allocated-slot-redefinition.set-first
  (list (mcr-sh (find-class 'mcr-k1)) (mcr-sh (find-class 'mcr-k2)))
  (5 5))

(defclass mcr-k1 () ((x :initform 1)) (:metaclass mcr-meta))
(deftest metaclass-class-allocated-slot-redefinition.class-redefined
  (list (mcr-sh (find-class 'mcr-k1)) (mcr-sh (find-class 'mcr-k2)))
  (5 5))

(reinitialize-instance (find-class 'mcr-k2))
(deftest metaclass-class-allocated-slot-redefinition.class-reinitialized
  (list (mcr-sh (find-class 'mcr-k1)) (mcr-sh (find-class 'mcr-k2)))
  (5 5))

(defclass mcr-meta (standard-class)
  ((sh :allocation :class :accessor mcr-sh)
   (own :initform :o :accessor mcr-own)))
(deftest metaclass-class-allocated-slot-redefinition.metaclass-redefined
  (list (mcr-sh (find-class 'mcr-k1)) (mcr-sh (find-class 'mcr-k2))
        (mcr-own (find-class 'mcr-k1)))
  (5 5 :o))

(defclass mcr-meta (standard-class)
  ((sh :allocation :class :initform 99 :accessor mcr-sh)
   (own :initform :o :accessor mcr-own)))
(defclass mcr-k3 () () (:metaclass mcr-meta))
(deftest metaclass-class-allocated-slot-redefinition.new-initform-only-where-unbound
  (list (mcr-sh (find-class 'mcr-k1)) (mcr-sh (find-class 'mcr-k3))
        (progn (setf (mcr-sh (find-class 'mcr-k3)) 3)
               (list (mcr-sh (find-class 'mcr-k1)) (mcr-sh (find-class 'mcr-k2)))))
  (5 5 (3 3)))
