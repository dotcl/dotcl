;;; The expansion of a DEFTYPE is the first value of its body. A body that ends in a call
;;; returning several values (INTERN, FIND-SYMBOL, GETHASH, FLOOR) used to hand the whole
;;; values object to TYPEP / TYPEXPAND, so the "symbol" was not EQ to the symbol it printed as
;;; and TYPEP said NIL (stmx's VERSION-TYPE, which interns the name of the version type).

(defpackage :%dmv (:use :cl))
(in-package :%dmv)

(defvar *seed* (intern "SEED/INT" :%dmv))
(deftype seed/int () 'integer)
(deftype via-intern () (intern "SEED/INT" :%dmv))
(deftype via-find-symbol () (find-symbol "SEED/INT" :%dmv))
(defvar *table* (make-hash-table))
(setf (gethash 1 *table*) 'string)
(deftype via-gethash () (gethash 1 *table*))

(in-package :cl-user)

(deftest deftype-multiple-value-expansion.intern
  (list (eq (dotcl:typexpand-1 '%dmv::via-intern) %dmv::*seed*)
        (typep -2 '%dmv::via-intern)
        (typep "x" '%dmv::via-intern))
  (t t nil))

(deftest deftype-multiple-value-expansion.find-symbol
  (list (eq (dotcl:typexpand-1 '%dmv::via-find-symbol) %dmv::*seed*)
        (typep 5 '%dmv::via-find-symbol))
  (t t))

(deftest deftype-multiple-value-expansion.gethash
  (list (typep "s" '%dmv::via-gethash) (typep 3 '%dmv::via-gethash))
  (t nil))

(deftype %dmv-declared () (intern "SEED/INT" :%dmv))
(declaim (type %dmv-declared *%dmv-var*))
(deftest deftype-multiple-value-expansion.declared-special
  (handler-case (progn (set '*%dmv-var* -2) (symbol-value '*%dmv-var*))
    (type-error () :type-error))
  -2)

(deftest deftype-multiple-value-expansion.typexpand-is-a-symbol
  (let ((e (dotcl:typexpand-1 '%dmv::via-intern)))
    (list (symbolp e) (symbol-name e) (eq (find-symbol "SEED/INT" :%dmv) e)))
  (t "SEED/INT" t))
