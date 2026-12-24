;;; READER-METHOD-CLASS / WRITER-METHOD-CLASS name the class of an accessor method, and the method is made
;;; with MAKE-INSTANCE while the metaclass's INITIALIZE-INSTANCE runs (AMOP, SBCL): that class's
;;; INITIALIZE-INSTANCE methods see the dynamic bindings of the metaclass's :AROUND method and may replace
;;; :FUNCTION. The direct slot definitions are made there too. The shape inheriting-readers,
;;; shared-preferences and canonicalized-initargs rely on.

(defvar *%ami-class* nil)
(defvar *%ami-slot-seen* nil)

(defclass %ami-meta (standard-class) ())
(defmethod dotcl-mop:validate-superclass ((c %ami-meta) (s standard-class)) t)
(defmethod initialize-instance :around ((c %ami-meta) &key)
  (let ((*%ami-class* c)) (call-next-method)))

(defclass %ami-dslot (dotcl-mop:standard-direct-slot-definition) ())
(defmethod initialize-instance :around ((d %ami-dslot) &rest initargs &key &allow-other-keys)
  (push (and *%ami-class* t) *%ami-slot-seen*)
  (apply #'call-next-method d initargs))
(defmethod dotcl-mop:direct-slot-definition-class ((c %ami-meta) &rest initargs)
  (declare (ignore initargs))
  (find-class '%ami-dslot))

(defclass %ami-reader-method (dotcl-mop:standard-reader-method) ())
(defclass %ami-writer-method (dotcl-mop:standard-writer-method) ())
(defvar *%ami-bound* nil)
(defmethod initialize-instance :around ((m %ami-reader-method) &rest initargs &key &allow-other-keys)
  (push (and *%ami-class* t) *%ami-bound*)
  (apply #'call-next-method m :function (lambda (args next) (declare (ignore next)) (list :r (car args)))
         initargs))
(defmethod initialize-instance :around ((m %ami-writer-method) &rest initargs &key &allow-other-keys)
  (push (and *%ami-class* t) *%ami-bound*)
  (apply #'call-next-method m :function (lambda (args next) (declare (ignore next)) (list :w (car args)))
         initargs))
(defmethod dotcl-mop:reader-method-class ((c %ami-meta) (d dotcl-mop:direct-slot-definition) &rest r)
  (declare (ignore r))
  (find-class '%ami-reader-method))
(defmethod dotcl-mop:writer-method-class ((c %ami-meta) (d dotcl-mop:direct-slot-definition) &rest r)
  (declare (ignore r))
  (find-class '%ami-writer-method))

(defclass %ami-base ()
  ((a :initarg :a :reader %ami-a :writer %ami-set-a)
   (b :accessor %ami-b :initform 5))
  (:metaclass %ami-meta))
(defclass %ami-sub (%ami-base) ()
  (:metaclass %ami-meta))

(deftest accessor-methods-made-in-class-init.reader-writer-accessor
  (let ((o (make-instance '%ami-base :a 3)))
    (list (eq (car (%ami-a o)) :r)
          (eq (car (%ami-set-a 9 o)) :w)
          (eq (car (%ami-b o)) :r)
          (eq (car (funcall #'(setf %ami-b) 1 o)) :w)
          (eq (car (%ami-a (make-instance '%ami-sub))) :r)))
  (t t t t t))

(deftest accessor-methods-made-in-class-init.dynamic-extent-and-slot-definitions
  ;; every method and every direct slot definition was initialized with the metaclass binding in force
  (list (and *%ami-bound* (every #'identity *%ami-bound*) t)
        (and *%ami-slot-seen* (every #'identity *%ami-slot-seen*) t)
        (symbol-name (class-name (class-of (first (dotcl-mop:generic-function-methods #'%ami-a)))))
        (symbol-name (class-name (class-of (first (dotcl-mop:generic-function-methods #'(setf %ami-b)))))))
  (t t "%AMI-READER-METHOD" "%AMI-WRITER-METHOD"))

(defclass %ami-plain ()
  ((x :initarg :x :accessor %ami-px :reader %ami-rx :writer %ami-wx)))

(deftest accessor-methods-made-in-class-init.standard-classes-unchanged
  (let ((o (make-instance '%ami-plain :x 1)))
    (%ami-wx 4 o)
    (setf (%ami-px o) (+ 1 (%ami-px o)))
    (list (%ami-rx o)
          (symbol-name (class-name (class-of (first (dotcl-mop:generic-function-methods #'%ami-px)))))))
  (5 "STANDARD-READER-METHOD"))
