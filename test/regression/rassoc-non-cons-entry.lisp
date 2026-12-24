;;; RASSOC, like ASSOC, rejects an alist element that is neither a cons nor NIL.

(deftest rassoc.non-cons-entry
  (list (handler-case (rassoc 2 '(5)) (type-error () :type-error))
        (handler-case (rassoc 2 '(5) :key #'1+) (type-error () :type-error))
        (handler-case (rassoc 2 '(5) :test #'=) (type-error () :type-error))
        (rassoc 2 '(nil (1 . 2)))
        (rassoc 9 '((1 . 2))))
  (:type-error :type-error :type-error (1 . 2) nil))
