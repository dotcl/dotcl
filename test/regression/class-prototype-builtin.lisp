;;; CLASS-PROTOTYPE of a built-in class answers an instance of that class (it used to signal an error), the
;;; same instance on every call; a class made by DEFCLASS still answers its own prototype.

(defun %cpb-proto (name)
  (handler-case (dotcl-mop:class-prototype (find-class name))
    (error () :error)))

(deftest class-prototype-builtin.instances
  (let ((bad nil))
    (dolist (n '(integer fixnum number real rational float single-float double-float ratio complex
                 symbol null list cons string character vector array hash-table function
                 sequence t))
      (let ((p (%cpb-proto n)))
        (unless (and (not (eq p :error)) (typep p n)) (push (list n p) bad))))
    bad)
  nil)

(deftest class-prototype-builtin.stable
  (let ((c (find-class 'integer)))
    (eq (dotcl-mop:class-prototype c) (dotcl-mop:class-prototype c)))
  t)

(defclass %cpb-user () ((a :initform 1)))

(deftest class-prototype-builtin.user-class
  (list (typep (%cpb-proto '%cpb-user) '%cpb-user)
        (eq (%cpb-proto '%cpb-user) (%cpb-proto '%cpb-user))
        (typep (%cpb-proto 'standard-object) 'standard-object))
  (t t t))
