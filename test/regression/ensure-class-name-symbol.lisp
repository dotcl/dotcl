;;; The name given to ENSURE-CLASS and ENSURE-CLASS-USING-CLASS is a class name, a symbol other
;;; than NIL: anything else is an error, and no class is made under a made-up symbol. Every
;;; expected value is what SBCL gives as well.

(defmacro %ecn-err (form)
  `(handler-case (progn ,form :no-error) (error () :error)))

(deftest ensure-class-name-symbol.number
  (%ecn-err (dotcl-mop:ensure-class-using-class nil 5))
  :error)

(deftest ensure-class-name-symbol.nil
  (%ecn-err (dotcl-mop:ensure-class-using-class nil nil))
  :error)

(deftest ensure-class-name-symbol.string
  (%ecn-err (dotcl-mop:ensure-class-using-class nil "ecn-str"))
  :error)

(deftest ensure-class-name-symbol.list
  (%ecn-err (dotcl-mop:ensure-class-using-class nil '(setf ecn-x)))
  :error)

(deftest ensure-class-name-symbol.ensure-class-number
  (%ecn-err (dotcl-mop:ensure-class 7))
  :error)

(deftest ensure-class-name-symbol.no-class-made
  (progn (%ecn-err (dotcl-mop:ensure-class-using-class nil "ecn-made"))
         (find-class (intern "ecn-made" :cl-user) nil))
  nil)

(deftest ensure-class-name-symbol.symbol-ok
  (class-name (dotcl-mop:ensure-class-using-class nil 'ecn-ok :direct-superclasses '()))
  ecn-ok)

(deftest ensure-class-name-symbol.keyword-ok
  (class-name (dotcl-mop:ensure-class-using-class nil :ecn-kw))
  :ecn-kw)

(deftest ensure-class-name-symbol.redefine-ok
  (let ((c (dotcl-mop:ensure-class-using-class nil 'ecn-re :direct-superclasses '())))
    (eq c (find-class 'ecn-re)))
  t)
