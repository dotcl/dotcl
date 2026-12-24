;;; A class object is a type specifier whatever its name: MAKE-ARRAY :ELEMENT-TYPE takes one
;;; that is not registered under its name (made with MAKE-INSTANCE on a metaclass, cl-avro
;;; builds its record classes this way), and the array is general.

(defvar *maecot-class*
  (make-instance 'standard-class :name (make-symbol "MAECOT-ANON")
                 :direct-superclasses (list (find-class 'standard-object))))

(deftest make-array-class-object-element-type.unregistered
  (let ((a (make-array 3 :element-type *maecot-class*)))
    (list (length a) (array-element-type a)))
  (3 t))

(defclass maecot-reg () ())
(deftest make-array-class-object-element-type.registered
  (length (make-array 2 :element-type (find-class 'maecot-reg)))
  2)
