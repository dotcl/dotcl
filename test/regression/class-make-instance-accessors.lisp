;;; A class made with MAKE-INSTANCE on a class metaobject class defines the reader and
;;; writer methods its direct slots name, even when the name is uninterned and the class is
;;; not registered under its name: the function is found by (FDEFINITION name) and works on
;;; instances of that class (cl-avro makes classes this way and removes the methods by name).

(defvar *cmia-reader* (make-symbol "CMIA-READER"))
(defvar *cmia-writer* (make-symbol "CMIA-WRITER"))
(defvar *cmia-class*
  (make-instance 'standard-class :name 'cmia-anon
                 :direct-superclasses (list (find-class 'standard-object))
                 :direct-slots (list (list :name 'a :initargs '(:a)
                                           :readers (list *cmia-reader*)
                                           :writers (list *cmia-writer*)))))

(deftest class-make-instance-accessors.fdefinition
  (list (functionp (fdefinition *cmia-reader*)) (functionp (fdefinition *cmia-writer*)))
  (t t))

(deftest class-make-instance-accessors.work
  (let ((o (make-instance *cmia-class* :a 5)))
    (funcall (fdefinition *cmia-writer*) 7 o)
    (list (funcall *cmia-reader* o)
          (length (dotcl-mop:generic-function-methods (fdefinition *cmia-reader*)))))
  (7 1))
