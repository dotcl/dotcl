;;; A custom metaclass's SLOT-BOUNDP-USING-CLASS is called by the initialization protocol only for
;;; a slot that has an initform, is named by SLOT-NAMES and was not set from an initarg of the call
;;; (the calls SBCL makes). A program that defines the method (a lazily loading slot) sees nothing else.

(defvar *sbh-log* nil)
(defclass sbh-meta (standard-class) ())
(defmethod dotcl-mop:validate-superclass ((c sbh-meta) (s standard-class)) t)
(defmethod dotcl-mop:slot-boundp-using-class ((c sbh-meta) obj slotd)
  (push (dotcl-mop:slot-definition-name slotd) *sbh-log*)
  (call-next-method))

(defclass sbh-1 () ((a :initarg :a :initform 10) (b :initform 20) (c)) (:metaclass sbh-meta))
(defclass sbh-2 () ((a) (z :initform 3)) (:metaclass sbh-meta))

(deftest slot-boundp-hook-calls.make-instance
  (progn (setq *sbh-log* nil) (make-instance 'sbh-1 :a 1) (reverse *sbh-log*))
  (b))

(deftest slot-boundp-hook-calls.make-instance-no-initargs
  (progn (setq *sbh-log* nil) (make-instance 'sbh-1) (reverse *sbh-log*))
  (a b))

(deftest slot-boundp-hook-calls.reinitialize-instance
  (let ((i (make-instance 'sbh-1)))
    (setq *sbh-log* nil) (reinitialize-instance i :a 5) (reverse *sbh-log*))
  nil)

(deftest slot-boundp-hook-calls.change-class
  (let ((i (make-instance 'sbh-1)))
    (setq *sbh-log* nil) (change-class i 'sbh-2) (reverse *sbh-log*))
  (z))

(deftest slot-boundp-hook-calls.initforms-still-apply
  (let ((i (make-instance 'sbh-1 :a 7)))
    (list (slot-value i 'a) (slot-value i 'b) (slot-boundp i 'c)))
  (7 20 nil))
