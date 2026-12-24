;;; AMOP accessor generic functions over one argument: no argument array per call, and the class of a slot
;;; definition, a method and a generic function is found without the general class-of chain.

(defclass moa-c () ((a :initarg :a :initform 1 :type fixnum) (b :allocation :class :initform 2)))
(defgeneric moa-gf (x))
(defmethod moa-gf ((x moa-c)) 1)

(defvar *moa-sink* nil)
(defvar *moa-class* (find-class 'moa-c))
(defvar *moa-sd* (first (dotcl-mop:class-slots *moa-class*)))
(defvar *moa-method* (first (dotcl-mop:generic-function-methods #'moa-gf)))

(defun %moa-bytes (thunk)
  (let ((base (min-allocated-bytes (lambda () (dotimes (i 1000) (setq *moa-sink* nil))) 5)))
    (funcall thunk)
    (- (min-allocated-bytes thunk 5) base)))

(deftest-compiled-only clos-mop-accessor-alloc.no-array-per-call
  (let ((rows (list (cons :name (lambda () (dotimes (i 1000) (setq *moa-sink* (dotcl-mop:slot-definition-name *moa-sd*)))))
                    (cons :allocation (lambda () (dotimes (i 1000) (setq *moa-sink* (dotcl-mop:slot-definition-allocation *moa-sd*)))))
                    (cons :type (lambda () (dotimes (i 1000) (setq *moa-sink* (dotcl-mop:slot-definition-type *moa-sd*)))))
                    (cons :finalized (lambda () (dotimes (i 1000) (setq *moa-sink* (dotcl-mop:class-finalized-p *moa-class*))))))))
    (loop for (k . f) in rows
          when (> (%moa-bytes f) (* 1000 16)) collect k))
  nil)

(deftest clos-mop-accessor-alloc.values
  (list (dotcl-mop:slot-definition-name *moa-sd*)
        (mapcar #'dotcl-mop:slot-definition-name (dotcl-mop:class-slots *moa-class*))
        (dotcl-mop:slot-definition-allocation (second (dotcl-mop:class-slots *moa-class*)))
        (dotcl-mop:slot-definition-type *moa-sd*)
        (dotcl-mop:slot-definition-initargs *moa-sd*)
        (dotcl-mop:class-finalized-p *moa-class*)
        (class-name (class-of *moa-sd*))
        (class-name (class-of *moa-method*))
        (class-name (class-of #'moa-gf))
        (class-name (class-of (first (dotcl-mop:class-direct-slots *moa-class*)))))
  (a (a b) :class fixnum (:a) t dotcl-mop:standard-effective-slot-definition standard-method
     standard-generic-function dotcl-mop:standard-direct-slot-definition))

(defclass moa-slotd (dotcl-mop:standard-direct-slot-definition) ())
(defclass moa-meta (standard-class) ())
(defmethod dotcl-mop:direct-slot-definition-class ((c moa-meta) &rest initargs)
  (declare (ignore initargs))
  (find-class 'moa-slotd))
(defclass moa-with-meta () ((x :initarg :x)) (:metaclass moa-meta))

(deftest clos-mop-accessor-alloc.custom-slot-definition-class
  (let ((sd (first (dotcl-mop:class-direct-slots (find-class 'moa-with-meta)))))
    (list (class-name (class-of sd)) (dotcl-mop:slot-definition-name sd)))
  (moa-slotd x))

(deftest clos-mop-accessor-alloc.method-on-slot-definition-name
  (let* ((sd *moa-sd*)
         (before (dotcl-mop:slot-definition-name sd)))
    (defmethod dotcl-mop:slot-definition-name ((s moa-slotd)) :mine)
    (let ((custom (dotcl-mop:slot-definition-name (first (dotcl-mop:class-direct-slots (find-class 'moa-with-meta)))))
          (plain (dotcl-mop:slot-definition-name sd)))
      (remove-method #'dotcl-mop:slot-definition-name
                     (find-method #'dotcl-mop:slot-definition-name nil (list (find-class 'moa-slotd))))
      (list before custom plain
            (dotcl-mop:slot-definition-name (first (dotcl-mop:class-direct-slots (find-class 'moa-with-meta)))))))
  (a :mine a x))
