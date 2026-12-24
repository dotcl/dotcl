;;; (SETF DOTCL-MOP:SLOT-DEFINITION-INITFUNCTION) lets a COMPUTE-EFFECTIVE-SLOT-DEFINITION
;;; method give an effective slot an initfunction, which MAKE-INSTANCE then runs.

(defclass sdi-meta (standard-class) ())
(defmethod dotcl-mop:validate-superclass ((a sdi-meta) (b standard-class)) t)
(defmethod dotcl-mop:compute-effective-slot-definition :around ((c sdi-meta) name dslots)
  (declare (ignorable dslots))
  (let ((s (call-next-method)))
    (when (eq name 'x)
      (setf (dotcl-mop:slot-definition-initfunction s) (lambda () 7)))
    s))
(defclass sdi-obj () ((x) (y :initform 1)) (:metaclass sdi-meta))

(deftest slot-definition-initfunction-setf.runs
  (let ((o (make-instance 'sdi-obj)))
    (list (slot-value o 'x) (slot-value o 'y)))
  (7 1))

(deftest slot-definition-initfunction-setf.reads-back
  (functionp (dotcl-mop:slot-definition-initfunction
              (find 'x (dotcl-mop:class-slots (find-class 'sdi-obj))
                    :key #'dotcl-mop:slot-definition-name)))
  t)

(deftest slot-definition-initfunction-setf.nil-clears
  (let ((s (find 'y (dotcl-mop:class-slots (find-class 'sdi-obj))
                 :key #'dotcl-mop:slot-definition-name)))
    (list (progn (setf (dotcl-mop:slot-definition-initfunction s) nil)
                 (dotcl-mop:slot-definition-initfunction s))))
  (nil))
