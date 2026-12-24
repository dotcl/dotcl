;;; A special variable declaimed through a DEFTYPE name that expands to a (FUNCTION ...)
;;; type, either as (DECLAIM (NAME VAR)) or (DECLAIM (TYPE NAME VAR)), takes a function
;;; as its DEFVAR / DEFPARAMETER value under EVAL with a handler around the form.

(deftype %ddfs-fn () '(function (t) t))
(deftype %ddfs-opt-fn () '(or null (function (t) t)))
(declaim (%ddfs-fn *ddfs-a*))
(declaim (type %ddfs-opt-fn *ddfs-b*))
(declaim (type %ddfs-opt-fn *ddfs-c*))

(defun %ddfs-eval (form)
  (handler-case (progn (eval form) :ok)
    (type-error () :type-error)
    (error (e) (list :other (princ-to-string e)))))

(deftest declaimed-deftype-function-special.bare-name
  (%ddfs-eval '(defparameter *ddfs-a* #'identity))
  :ok)

(deftest declaimed-deftype-function-special.or-null
  (%ddfs-eval '(defvar *ddfs-b* nil))
  :ok)

(deftest declaimed-deftype-function-special.non-function-refused
  (%ddfs-eval '(defparameter *ddfs-c* 5))
  :type-error)
