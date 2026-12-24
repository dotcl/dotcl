;;; A call of an AMOP accessor generic function with one argument runs the default method's function directly
;;; while the generic function holds only that method.

(defclass pdc-c () ((pdc-a :initarg :a) (pdc-b)))
(defclass pdc-slotd (dotcl-mop:standard-direct-slot-definition) ())
(defclass pdc-meta (standard-class) ())
(defmethod dotcl-mop:direct-slot-definition-class ((c pdc-meta) &rest initargs)
  (declare (ignore initargs))
  (find-class 'pdc-slotd))
(defclass pdc-m () ((pdc-x :initarg :x)) (:metaclass pdc-meta))

(defvar *pdc-class* (find-class 'pdc-c))
(defvar *pdc-sd* (first (dotcl-mop:class-slots *pdc-class*)))
(defun pdc-slow () (dotcl::%clos-counter 4))
(defun pdc-name (sd) (dotcl-mop:slot-definition-name sd))
(defun pdc-names (sd n) (let ((r nil)) (dotimes (i n r) (setq r (dotcl-mop:slot-definition-name sd)))))
(defun pdc-supers (c) (mapcar #'class-name (dotcl-mop:class-direct-superclasses c)))

(deftest-emitting-only clos-protocol-direct-call.runs-without-the-generic-function
  (progn (pdc-names *pdc-sd* 3)
         (let ((before (pdc-slow)))
           (pdc-names *pdc-sd* 1000)
           (- (pdc-slow) before)))
  0)

(deftest clos-protocol-direct-call.values
  (list (pdc-name *pdc-sd*) (pdc-supers (find-class 'pdc-meta))
        (mapcar #'pdc-name (dotcl-mop:class-slots *pdc-class*))
        (handler-case (pdc-name 3) (error () :error))
        (handler-case (dotcl-mop:slot-definition-name) (error () :error))
        (funcall #'dotcl-mop:slot-definition-name *pdc-sd*)
        (flet ((dotcl-mop:slot-definition-name (x) (list :local x))) (dotcl-mop:slot-definition-name 1)))
  (pdc-a (standard-class) (pdc-a pdc-b) :error :error pdc-a (:local 1)))

(deftest clos-protocol-direct-call.user-method-added-and-removed
  (let ((sd (first (dotcl-mop:class-direct-slots (find-class 'pdc-m)))))
    (pdc-names sd 5)
    (let ((before (pdc-name sd)))
      (defmethod dotcl-mop:slot-definition-name ((s pdc-slotd)) (list :user (call-next-method)))
      (let ((during (list (pdc-name sd) (pdc-name *pdc-sd*))))
        (remove-method #'dotcl-mop:slot-definition-name
                       (find-method #'dotcl-mop:slot-definition-name nil (list (find-class 'pdc-slotd))))
        (list before during (pdc-name sd) (pdc-name *pdc-sd*)))))
  (pdc-x ((:user pdc-x) pdc-a) pdc-x pdc-a))
