;;; Under a custom metaclass, the FINALIZE-INHERITANCE methods do not run at DEFCLASS
;;; but at the first MAKE-INSTANCE, ENSURE-FINALIZED or subclass definition, as in
;;; SBCL. A metaclass method that depends on a method defined after the DEFCLASS form
;;; (cl-avro serializes the class in a FINALIZE-INHERITANCE :AROUND method, which calls a
;;; method defined for the class right after its DEFCLASS) then finds it in place.

(defvar *fh-log* nil)
(defclass fh-meta (standard-class) ())
(defmethod dotcl-mop:validate-superclass ((c fh-meta) (s standard-class)) t)
(defmethod dotcl-mop:finalize-inheritance :after ((c fh-meta))
  (push (class-name c) *fh-log*))

(defclass fh-c () ((a :initform 1)) (:metaclass fh-meta))

(deftest finalize-hooks-deferred.not-run-at-defclass
  (list (copy-list *fh-log*) (dotcl-mop:class-finalized-p (find-class 'fh-c)))
  (nil nil))

(deftest finalize-hooks-deferred.run-at-make-instance
  (progn (make-instance 'fh-c)
         (make-instance 'fh-c)
         (list (copy-list *fh-log*) (dotcl-mop:class-finalized-p (find-class 'fh-c))))
  ((fh-c) t))

(defclass fh-d () () (:metaclass fh-meta))
(deftest finalize-hooks-deferred.ensure-finalized
  (progn (dotcl-mop:finalize-inheritance (find-class 'fh-d))
         (list (count 'fh-d *fh-log*) (dotcl-mop:class-finalized-p (find-class 'fh-d))))
  (1 t))

(defclass fh-e () () (:metaclass fh-meta))
(defclass fh-f (fh-e) () (:metaclass fh-meta))
(deftest finalize-hooks-deferred.subclass-finalizes-superclass
  (list (count 'fh-e *fh-log*) (count 'fh-f *fh-log*))
  (1 0))

;; the order cl-avro needs: the :around method calls a generic function whose
;; method for the new class is defined after the DEFCLASS form
(defvar *fh-und* nil)
(defgeneric fh-underlying (c))
(defclass fh-meta2 (standard-class) ())
(defmethod dotcl-mop:validate-superclass ((c fh-meta2) (s standard-class)) t)
(defmethod dotcl-mop:finalize-inheritance :around ((c fh-meta2))
  (prog1 (call-next-method)
    (push (fh-underlying c) *fh-und*)))
(defclass fh-g () () (:metaclass fh-meta2))
(defmethod fh-underlying ((c (eql (find-class 'fh-g)))) :g)
(deftest finalize-hooks-deferred.method-defined-after-defclass
  (progn (make-instance 'fh-g) *fh-und*)
  (:g))
