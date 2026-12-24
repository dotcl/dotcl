;;; DEFCLASS hands ENSURE-CLASS-USING-CLASS the :METACLASS it was written with: a class name. A
;;; method that compares it with names (metap's check that a class is not given a metaclass
;;; other than the one its mixin implies) then works.

(defclass %ecm-meta (standard-class) ())
(defmethod dotcl-mop:validate-superclass ((c %ecm-meta) (s standard-class)) t)

(defvar *ecm-seen* nil)

(defun %ecm-define (form)
  "FORM (a DEFCLASS) evaluated under an :AROUND method that records the :METACLASS it is given."
  (let ((m (eval '(defmethod dotcl-mop:ensure-class-using-class :around (class name &rest keys)
                    (when (eq name '%ecm-probe)
                      (setf *ecm-seen* (if (member :metaclass keys) (getf keys :metaclass) :absent)))
                    (apply #'call-next-method class name keys)))))
    (unwind-protect (eval form)
      (remove-method #'dotcl-mop:ensure-class-using-class m))))

(deftest ensure-class-using-class-metaclass-name.symbol-as-written
  (progn (%ecm-define '(defclass %ecm-probe () () (:metaclass %ecm-meta)))
         (list *ecm-seen* (class-name (class-of (find-class '%ecm-probe)))))
  (%ecm-meta %ecm-meta))

(deftest ensure-class-using-class-metaclass-name.member-test
  (progn (%ecm-define '(defclass %ecm-probe () () (:metaclass %ecm-meta)))
         (and (member *ecm-seen* '(standard-class %ecm-meta)) t))
  t)

(deftest ensure-class-using-class-metaclass-name.no-option
  (progn (%ecm-define '(defclass %ecm-probe () ()))
         (list (and (member *ecm-seen* '(:absent standard-class)) t)
               (class-name (class-of (find-class '%ecm-probe)))))
  (t standard-class))
