;;; The metaobject class hierarchy of AMOP 5.3: classes are specializers, specializers, generic functions,
;;; methods and slot definitions are metaobjects, generic functions are funcallable standard objects.

(defgeneric %mmc-gf (a))
(defclass %mmc-a () ((x :initarg :x)))
(defmethod %mmc-gf ((a %mmc-a)) 1)

(deftest mop-metaobject-classes.instances
  (let ((m (first (dotcl-mop:generic-function-methods #'%mmc-gf)))
        (sd (first (dotcl-mop:class-direct-slots (find-class '%mmc-a)))))
    (list (typep (find-class 'integer) 'dotcl-mop:specializer)
          (typep (find-class '%mmc-a) 'dotcl-mop:specializer)
          (typep (find-class '%mmc-a) 'dotcl-mop:metaobject)
          (typep #'%mmc-gf 'dotcl-mop:metaobject)
          (typep #'%mmc-gf 'dotcl-mop:funcallable-standard-object)
          (typep m 'dotcl-mop:metaobject)
          (typep sd 'dotcl-mop:metaobject)
          (typep sd 'dotcl-mop:specializer)
          (typep #'car 'dotcl-mop:metaobject)
          (typep (make-instance '%mmc-a) 'dotcl-mop:metaobject)
          (typep 5 'dotcl-mop:specializer)))
  (t t t t t t t nil nil nil nil))

(deftest mop-metaobject-classes.cpl
  (list (mapcar #'class-name (dotcl-mop:class-precedence-list (find-class 'standard-class)))
        (mapcar #'class-name (dotcl-mop:class-precedence-list (find-class 'standard-generic-function)))
        (subtypep 'generic-function 'dotcl-mop:metaobject)
        (subtypep 'standard-method 'dotcl-mop:metaobject)
        (subtypep 'dotcl-mop:specializer 'dotcl-mop:metaobject)
        (subtypep 'class 'dotcl-mop:specializer))
  ((standard-class class dotcl-mop:specializer dotcl-mop:metaobject standard-object t)
    (standard-generic-function generic-function dotcl-mop:metaobject dotcl-mop:funcallable-standard-object
     function standard-object t)
    t t t t))

(deftest mop-metaobject-classes.class-of-as-type
  (list (typep (find-class '%mmc-a) (class-of (find-class '%mmc-a)))
        (typep #'%mmc-gf (class-of #'%mmc-gf))
        (eq (find-class '%mmc-a) (eval `(the ,(class-of (find-class '%mmc-a)) ',(find-class '%mmc-a))))
        (typep (first (dotcl-mop:generic-function-methods #'%mmc-gf))
               (class-of (first (dotcl-mop:generic-function-methods #'%mmc-gf)))))
  (t t t t))
