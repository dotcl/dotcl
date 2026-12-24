;;; SORT and STABLE-SORT of a dotted list signal a TYPE-ERROR whose datum is the last cdr and whose
;;; expected type is LIST (a dotted list is not a sequence); a proper list, a vector and NIL are sorted
;;; as before. Every expected value is what SBCL gives as well.

(defun %sdl (form)
  (handler-case (eval form)
    (type-error (c) (list :type-error (type-error-datum c) (type-error-expected-type c)))))

(deftest sort-dotted-list.sort
  (%sdl '(sort (cons 3 2) #'<))
  (:type-error 2 list))

(deftest sort-dotted-list.stable-sort
  (%sdl '(stable-sort (cons 3 2) #'<))
  (:type-error 2 list))

(deftest sort-dotted-list.longer
  (%sdl '(sort (list* 3 1 2 'x) #'<))
  (:type-error x list))

(deftest sort-dotted-list.key
  (%sdl '(stable-sort (list* 3 1 'y) #'< :key #'identity))
  (:type-error y list))

(deftest sort-dotted-list.proper-lists-unchanged
  (list (sort (list 3 1 2) #'<) (stable-sort (list 3 1 2) #'>) (sort nil #'<) (coerce (sort (vector 3 1 2) #'<) 'list))
  ((1 2 3) (3 2 1) nil (1 2 3)))
