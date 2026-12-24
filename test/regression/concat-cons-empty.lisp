;;; (concatenate 'cons) of nothing is NIL, which is not a CONS: type-error.

(deftest concat-cons.empty-is-type-error
  (list (handler-case (concatenate 'cons nil) (type-error () :type-error))
        (handler-case (concatenate 'cons) (type-error () :type-error))
        (handler-case (concatenate '(cons integer) nil nil) (type-error () :type-error))
        (concatenate 'cons '(1) '(2))
        (concatenate 'list nil))
  (:type-error :type-error :type-error (1 2) nil))
