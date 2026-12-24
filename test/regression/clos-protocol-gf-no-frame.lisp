;;; The AMOP accessor generic functions (SLOT-DEFINITION-NAME, CLASS-SLOTS, ...) run their default method
;;; without a next-method frame, and a program's method on them still reaches that default with
;;; CALL-NEXT-METHOD.

(defclass pgn-c () ((pgn-a :initarg :a)))
(defgeneric pgn-f (x))
(defmethod pgn-f ((x pgn-c)) 1)

(defun %pgn-pushes () (dotnet:static "DotCL.Runtime" "NextMethodFramePushes"))

(defvar *pgn-class* (find-class 'pgn-c))
(defvar *pgn-sd* (first (dotcl-mop:class-slots *pgn-class*)))
(defvar *pgn-method* (first (dotcl-mop:generic-function-methods #'pgn-f)))

(defun %pgn-run (n)
  (dotimes (i n)
    (funcall (function dotcl-mop:slot-definition-name) *pgn-sd*)
    (funcall (function dotcl-mop:slot-definition-initargs) *pgn-sd*)
    (funcall (function dotcl-mop:class-slots) *pgn-class*)
    (funcall (function dotcl-mop:class-precedence-list) *pgn-class*)
    (funcall (function dotcl-mop:class-direct-superclasses) *pgn-class*)
    (funcall (function dotcl-mop:class-finalized-p) *pgn-class*)
    (funcall (function dotcl-mop:generic-function-methods) (function pgn-f))
    (funcall (function dotcl-mop:method-specializers) *pgn-method*)))

(deftest-emitting-only clos-protocol-gf-no-frame.no-frame-pushed
  (progn (%pgn-run 5)
         (let ((before (%pgn-pushes)))
           (%pgn-run 500)
           (- (%pgn-pushes) before)))
  0)

(defclass pgn-slotd (dotcl-mop:standard-direct-slot-definition) ())
(defclass pgn-meta (standard-class) ())
(defmethod dotcl-mop:direct-slot-definition-class ((c pgn-meta) &rest initargs)
  (declare (ignore initargs))
  (find-class 'pgn-slotd))
(defclass pgn-m () ((pgn-x :initarg :x)) (:metaclass pgn-meta))

(deftest clos-protocol-gf-no-frame.user-method-reaches-the-default
  (let ((sd (first (dotcl-mop:class-direct-slots (find-class 'pgn-m)))))
    (%pgn-run 5)
    (defmethod dotcl-mop:slot-definition-name ((s pgn-slotd)) (list :wrapped (call-next-method)))
    (defmethod dotcl-mop:slot-definition-name :around ((s pgn-slotd)) (list :around (call-next-method)))
    (prog1 (list (dotcl-mop:slot-definition-name sd) (dotcl-mop:slot-definition-name *pgn-sd*))
      (remove-method #'dotcl-mop:slot-definition-name
                     (find-method #'dotcl-mop:slot-definition-name '(:around) (list (find-class 'pgn-slotd))))
      (remove-method #'dotcl-mop:slot-definition-name
                     (find-method #'dotcl-mop:slot-definition-name nil (list (find-class 'pgn-slotd))))))
  ((:around (:wrapped pgn-x)) pgn-a))

(deftest clos-protocol-gf-no-frame.values-after-the-user-methods-are-gone
  (list (dotcl-mop:slot-definition-name *pgn-sd*)
        (dotcl-mop:slot-definition-name (first (dotcl-mop:class-direct-slots (find-class 'pgn-m))))
        (mapcar #'dotcl-mop:slot-definition-name (dotcl-mop:class-slots *pgn-class*))
        (length (dotcl-mop:generic-function-methods #'pgn-f)))
  (pgn-a pgn-x (pgn-a) 1))
