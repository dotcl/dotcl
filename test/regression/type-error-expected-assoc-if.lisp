;;; ASSOC-IF / RASSOC-IF over an alist whose element is not a list: the type-error names LIST.

(defmacro %tea (form)
  `(handler-case ,form
     (type-error (e) (list (type-error-datum e) (type-error-expected-type e)))
     (error (e) (list :other (type-of e)))))

(deftest type-error-assoc-if.entry-not-a-list
  (list (%tea (assoc-if (function identity) (list 1 2 3))) (%tea (rassoc-if (function identity) (list 1 2 3))))
  ((1 list) (1 list)))

(deftest type-error-assoc-if.still-works
  (list (assoc-if (function evenp) (list (cons 1 :a) nil (cons 2 :b))) (rassoc-if (function symbolp) (list (cons 1 :a))))
  ((2 . :b) (1 . :a)))
