;;; CONCATENATE with a result type that is a union of list types, (OR CONS NULL): the result is a
;;; list, and it has to be of the union (CLHS 17.3 concatenate).

(deftest concatenate-or-list.union-of-list-types
  (list (concatenate '(or cons null) nil)
        (concatenate '(or cons null) '(1) '(2))
        (concatenate '(or null cons) nil nil)
        (concatenate '(or cons null) "ab")
        (concatenate '(or null (cons integer)) '(1 2)))
  (nil (1 2) nil (#\a #\b) (1 2)))

(deftest concatenate-or-list.result-must-be-of-the-union
  (list (handler-case (concatenate '(or null (cons integer)) '(a)) (type-error () :type-error))
        (handler-case (concatenate '(or cons) nil) (type-error () :type-error))
        (handler-case (concatenate 'cons nil) (type-error () :type-error))
        (concatenate 'list nil)
        (concatenate 'null nil))
  (:type-error :type-error :type-error nil nil))
