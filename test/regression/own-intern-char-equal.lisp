;;; A package that defines its own INTERN or CHAR= (its own symbol, not CL's) gets an
;;; ordinary function call, not the inline code for the CL function: the compiler used to
;;; recognise these two by symbol name alone (cl-avro exports a generic function INTERN
;;; taking keyword arguments).

(defpackage :own-fn-pkg (:use :cl) (:shadow #:intern #:char=) (:export #:intern #:char=))
(in-package :own-fn-pkg)
(defun intern (a b c) (list :intern a b c))
(defun char= (a b) (list :char= a b))
(defgeneric own-gf (x &key k))
(in-package :cl-user)

(deftest own-intern-char-equal.intern
  (own-fn-pkg:intern 1 2 3)
  (:intern 1 2 3))

(deftest own-intern-char-equal.char-equal
  (own-fn-pkg:char= 1 2)
  (:char= 1 2))

(deftest own-intern-char-equal.cl-versions-unchanged
  (list (symbol-name (intern "OWN-FN-X" :own-fn-pkg)) (char= #\a #\a) (char= #\a #\b))
  ("OWN-FN-X" t nil))
