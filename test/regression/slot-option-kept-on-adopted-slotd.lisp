;;; A slot definition a program's MAKE-INSTANCE method returns for the class
;;; DIRECT-SLOT-DEFINITION-CLASS chose (hu.dwim.perec does this) keeps the slot
;;; options DEFCLASS was given: INITIALIZE-INSTANCE of the metaclass still sees
;;; them in its :DIRECT-SLOTS plists, one with a NIL value included.

(defclass soka-meta (standard-class) ())
(defmethod dotcl-mop:validate-superclass ((a soka-meta) (b standard-class)) t)
(defmethod dotcl-mop:direct-slot-definition-class ((c soka-meta) &rest args &key &allow-other-keys)
  (declare (ignore args))
  (find-class 'dotcl-mop:standard-direct-slot-definition))
(defmethod make-instance :around ((class (eql (find-class 'dotcl-mop:standard-direct-slot-definition)))
                                  &rest args &key &allow-other-keys)
  (let ((clean (loop for (k v) on args by #'cddr unless (eq k :flag) append (list k v))))
    (apply #'call-next-method class clean)))

(defvar *soka-plists* nil)
(defmethod initialize-instance :around ((c soka-meta) &rest args &key direct-slots &allow-other-keys)
  (setf *soka-plists* direct-slots)
  (apply #'call-next-method c args))

(defclass soka-obj () ((a :flag nil) (b :flag t)) (:metaclass soka-meta))

(deftest slot-option-kept-on-adopted-slotd.nil-value
  (let ((pl (find 'a *soka-plists* :key (lambda (p) (getf p :name)))))
    (list (getf pl :flag :absent) (and (member :flag pl) t)))
  (nil t))

(deftest slot-option-kept-on-adopted-slotd.t-value
  (let ((pl (find 'b *soka-plists* :key (lambda (p) (getf p :name)))))
    (getf pl :flag :absent))
  t)
