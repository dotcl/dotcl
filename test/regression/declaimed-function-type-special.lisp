;;; A special variable proclaimed to hold a (FUNCTION ...) type takes a function as
;;; its DEFVAR / DEFPARAMETER value, under EVAL as well as compiled, with a handler
;;; established around the form. The type tests as FUNCTION; a value that is not a
;;; function is still refused.

(declaim (type (or null (function (symbol) string)) *dfts-a*))
(declaim (type (or null (function (symbol) string)) *dfts-b*))
(declaim (type (function (t) t) *dfts-c*))
(declaim (type (and (function (t) t) (not null)) *dfts-d*))
(declaim (type (or null (function (symbol) string)) *dfts-e*))

(defun %dfts-eval (form)
  (handler-case (progn (eval form) :ok)
    (type-error () :type-error)
    (error (e) (list :other (princ-to-string e)))))

(deftest declaimed-function-type-special.defparameter-function
  (%dfts-eval '(defparameter *dfts-a* (lambda (s) (string-downcase (symbol-name s)))))
  :ok)

(deftest declaimed-function-type-special.defvar-nil
  (%dfts-eval '(defvar *dfts-b* nil))
  :ok)

(deftest declaimed-function-type-special.bare-function-type
  (%dfts-eval '(defparameter *dfts-c* #'identity))
  :ok)

(deftest declaimed-function-type-special.and-not-null
  (%dfts-eval '(defparameter *dfts-d* #'identity))
  :ok)

(deftest declaimed-function-type-special.non-function-refused
  (%dfts-eval '(defparameter *dfts-e* 5))
  :type-error)
