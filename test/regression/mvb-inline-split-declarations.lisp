;;; A declaration of an inline function does not reach the body of a MULTIPLE-VALUE-BIND around a
;;; call of it.

(declaim (inline mvb-decl-special mvb-decl-types))

(defun mvb-decl-special (a)
  (declare (special *mvb-decl-q*))
  (values a a))

(defun mvb-decl-types (a b)
  (declare (type fixnum a b) (optimize speed))
  (values (+ a b) (- a b)))

(deftest mvb-inline-split-declarations.special
  (let ((*mvb-decl-q* :lexical))
    (progv '(*mvb-decl-q*) '(:dynamic)
      (multiple-value-bind (u v) (mvb-decl-special 1)
        (list u v *mvb-decl-q*))))
  (1 1 :lexical))

(deftest mvb-inline-split-declarations.parameter-types
  (multiple-value-bind (u v) (mvb-decl-types 5 3)
    (list u v))
  (8 2))
