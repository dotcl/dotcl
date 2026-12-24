;;; A DECLAIM FTYPE gives the &OPTIONAL parameters of the DEFUN that follows a type to check, as it does the
;;; required ones: a supplied argument of the wrong type signals TYPE-ERROR, an unsupplied one takes its default.
;;; An &OPTIONAL parameter with no initform is NIL when unsupplied, which the type need not admit, so it is not checked.

(declaim (ftype (function (integer &optional (or symbol function)) t) foa-f1))
(defun foa-f1 (a &optional (g 'left)) (declare (ignore a)) g)

(declaim (ftype (function (integer &optional integer) t) foa-f2))
(defun foa-f2 (a &optional b) (list a b))

(declaim (ftype (function (integer &optional integer integer) t) foa-f3))
(defun foa-f3 (a &optional (b 1) (c 2)) (list a b c))

(deftest ftype-optional-arg-check.supplied-wrong-type-signals
  (list (handler-case (foa-f1 1 "str") (type-error () :type-error))
        (handler-case (foa-f3 1 2 "x") (type-error () :type-error))
        (handler-case (foa-f3 1 "x") (type-error () :type-error)))
  (:type-error :type-error :type-error))

(deftest ftype-optional-arg-check.right-type-and-defaults-pass
  (list (foa-f1 1) (foa-f1 1 'right) (foa-f1 1 (quote car)) (foa-f3 1) (foa-f3 1 5) (foa-f3 1 5 6))
  (left right car (1 1 2) (1 5 2) (1 5 6)))

(deftest ftype-optional-arg-check.no-initform-is-not-checked
  (list (foa-f2 1) (foa-f2 1 2))
  ((1 nil) (1 2)))
