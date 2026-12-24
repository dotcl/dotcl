;;; A struct slot declared (or function ...), package or structure-object is checked without the
;;; general TYPEP: the answer for a plain object, a function, a package or a structure instance
;;; comes from the built test. esrap's result structures check such slots on every parse step.

(defstruct tcsc-thing a)
(deftype tcsc-index () '(integer 0 4611686018427387900))

(defstruct (tcsc-fn (:constructor make-tcsc-fn (x))) (x nil :type (or function tcsc-index)))
(defstruct (tcsc-pk (:constructor make-tcsc-pk (x))) (x nil :type (or package tcsc-index)))
(defstruct (tcsc-so (:constructor make-tcsc-so (x))) (x nil :type (or structure-object list)))
(defstruct (tcsc-base (:constructor make-tcsc-base (x))) (x nil :type (or null tcsc-index)))

(deftest typep-cl-names-slot-check.answers
  (flet ((ok (maker v) (handler-case (progn (funcall maker v) t) (error () nil))))
    (list (ok #'make-tcsc-fn #'car) (ok #'make-tcsc-fn 5) (ok #'make-tcsc-fn "s") (ok #'make-tcsc-fn nil)
          (ok #'make-tcsc-pk (find-package "CL")) (ok #'make-tcsc-pk 5) (ok #'make-tcsc-pk :k)
          (ok #'make-tcsc-so (make-tcsc-thing)) (ok #'make-tcsc-so '(1)) (ok #'make-tcsc-so nil)
          (ok #'make-tcsc-so 5) (ok #'make-tcsc-so "s")))
  (t t nil nil t t nil t t t nil nil))

(deftest typep-cl-names-slot-check.typep
  (let ((fn (lambda (x) x)))
    (list (typep fn '(or function tcsc-index)) (typep 3 '(or function tcsc-index)) (typep "s" '(or function tcsc-index))
          (typep (find-package "CL") 'package) (typep 'cl 'package)
          (typep (make-tcsc-thing) 'structure-object) (typep nil 'structure-object) (typep 3 'structure-object)
          (typep (make-hash-table) 'structure-object)))
  (t t nil t nil t nil nil nil))
