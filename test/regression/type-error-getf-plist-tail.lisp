;;; GETF of a property list whose tail is not a cons (an odd-length list, or a dotted one): the
;;; type-error names the bad tail and CONS. NIL is a LIST, so the old LIST said that NIL was of the
;;; expected type.

(defmacro %tegf (form)
  `(handler-case ,form
     (type-error (e) (list (type-error-datum e) (type-error-expected-type e)))
     (error (e) (list :other (type-of e)))))

(deftest type-error-getf-tail.odd-length
  (list (%tegf (getf (list :a) :a)) (%tegf (getf (list :a 1 :b) :c)))
  ((nil cons) (nil cons)))

(deftest type-error-getf-tail.dotted
  (list (%tegf (getf (list* :a 1 3) :b)))
  ((3 cons)))

(deftest type-error-getf-tail.still-works
  (list (getf (list :a 1 :b 2) :b) (getf (list :a 1) :c 9) (getf nil :a))
  (2 9 nil))
