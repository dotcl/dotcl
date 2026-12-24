;;; SUBTYPEP knows that a CONS type with an empty car or cdr, however the emptiness is written, holds
;;; no object, and a SATISFIES predicate that signals an error while SUBTYPEP asks it about an object
;;; of the type's own members does not reach the debugger.

(deftest subtypep-empty-cons.nested
  (list (multiple-value-list (subtypep '(cons (or) *) nil))
        (multiple-value-list (subtypep '(cons * (or)) nil))
        (multiple-value-list (subtypep '(cons (cons (or) t) *) nil))
        (multiple-value-list (subtypep '(cons (cons (or) t) *) 'function))
        (multiple-value-list (subtypep '(cons (and cons (simple-array (or))) *) nil))
        (multiple-value-list (subtypep '(or function (cons (cons (or) (cons integer *)) *)) 'function))
        (multiple-value-list (subtypep 'function '(or function (cons (cons (or) integer) *)))))
  ((t t) (t t) (t t) (t t) (t t) (t t) (t t)))

(deftest subtypep-empty-cons.nonempty-unchanged
  (list (multiple-value-list (subtypep '(cons integer *) nil))
        (multiple-value-list (subtypep '(cons (cons integer t) *) 'cons))
        (multiple-value-list (subtypep '(cons (or integer string) *) '(cons t t))))
  ((nil t) (t t) (t t)))

(defvar *%sces-hook-calls* 0)

(defun %sces-calls (thunk)
  (let ((*%sces-hook-calls* 0)
        (*debugger-hook* (lambda (c h) (declare (ignore c h)) (incf *%sces-hook-calls*) nil)))
    (list (funcall thunk) *%sces-hook-calls*)))

(deftest subtypep-satisfies-error.no-debugger
  (list (%sces-calls (lambda () (multiple-value-list (subtypep '(and (satisfies evenp) (eql 5/8)) nil))))
        (%sces-calls (lambda () (multiple-value-list (subtypep '(and (eql 1.0) (satisfies oddp)) 'integer))))
        (%sces-calls (lambda () (multiple-value-list (subtypep '(eql 5/8) '(and (satisfies evenp) (satisfies oddp))))))
        (%sces-calls (lambda () (multiple-value-list (subtypep '(member 1 5/8) '(or (satisfies evenp) cons))))))
  (((nil nil) 0) ((nil nil) 0) ((nil nil) 0) ((nil nil) 0)))
