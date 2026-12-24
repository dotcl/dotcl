;;; DEFTYPE of a symbol of the COMMON-LISP package is refused like DEFUN, DEFMACRO, DEFCLASS and DEFSTRUCT of
;;; one: the standard types keep their meaning (SUBTYPEP INTEGER STRING stays false). A symbol of
;;; the program's own package is still free to be a type, and WITHOUT-PACKAGE-LOCKS lifts the check.
;;; Every expected value is what SBCL gives as well, except that dotcl's condition is a PACKAGE-ERROR.

(defmacro %dpl-err (form)
  `(handler-case (progn (eval ',form) :no-error) (package-error () :package-error)))

(deftest deftype-package-lock.integer
  (list (%dpl-err (deftype integer () 'string))
        (subtypep 'integer 'string)
        (typep 5 'integer))
  (:package-error nil t))

(deftest deftype-package-lock.t
  (list (%dpl-err (deftype t () 'string)) (typep 5 't))
  (:package-error t))

(deftest deftype-package-lock.list
  (list (%dpl-err (deftype list () 'string)) (typep '(1) 'list))
  (:package-error t))

(deftest deftype-package-lock.keyword
  (list (%dpl-err (deftype keyword () 'string)) (typep :k 'keyword))
  (:package-error t))

(deftest deftype-package-lock.car
  (%dpl-err (deftype car () 'string))
  :package-error)

(deftest deftype-package-lock.user-type
  (progn (deftype dpl-user () '(integer 1 3)) (list (typep 2 'dpl-user) (typep 5 'dpl-user)))
  (t nil))

(deftest deftype-package-lock.user-type-redefined
  (progn (deftype dpl-user2 () 'string) (deftype dpl-user2 () 'integer) (typep 5 'dpl-user2))
  t)

(deftest deftype-package-lock.keyword-package-symbol
  (progn (eval '(deftype :dpl-kw () 'string)) (typep "s" :dpl-kw))
  t)
