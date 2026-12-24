;;; MEMBER and ASSOC with the default EQL test, for each kind of item (symbol, fixnum, character, other number, string,
;;; list), a list that is dotted, improper or not a list at all, and elements that came back as multiple values.

(declaim (notinline mai-member mai-assoc mai-vals))
(defun mai-member (x l) (member x l))
(defun mai-assoc (x l) (assoc x l))
(defun mai-vals (n) (values n 2 3))

(deftest member-assoc-item-types.member
  (list (mai-member 'b '(a b c)) (mai-member 'z '(a b c)) (mai-member 7 '(1 7 9)) (mai-member 8 '(1 7 9))
        (mai-member #\b '(#\a #\b)) (mai-member #\z '(#\a #\b)) (mai-member 2.5 '(1 2.5 3)) (mai-member 2.5 '(1 2.50d0))
        (mai-member (expt 2 70) (list 1 (expt 2 70) 3)) (mai-member "a" '("a" "b")) (mai-member '(1) '((1) (2)))
        (mai-member nil '(a nil b)) (mai-member 1 nil) (mai-member 1 '(0 1 . 2)) (mai-member 1 '(1 . 2)))
  ((b c) nil (7 9) nil (#\b) nil (2.5 3) nil (1180591620717411303424 3) nil nil (nil b) nil (1 . 2) (1 . 2)))
(deftest member-assoc-item-types.member-errors
  (list (handler-case (mai-member 3 '(1 2 . 5)) (type-error () :type-error))
        (handler-case (mai-member 1 5) (type-error () :type-error))
        (handler-case (mai-member 1 "abc") (type-error () :type-error)))
  (:type-error :type-error :type-error))
(deftest member-assoc-item-types.member-values
  (list (mai-member 5 (list 1 (mai-vals 5) 9)) (mai-member (mai-vals 7) '(1 7 9)) (mai-member #\a (list (mai-vals #\a))))
  ((5 9) (7 9) (#\a)))
(deftest member-assoc-item-types.assoc
  (list (mai-assoc 'b '((a . 1) (b . 2))) (mai-assoc 'z '((a . 1))) (mai-assoc 7 '((1 . a) (7 . b))) (mai-assoc 8 '((1 . a)))
        (mai-assoc #\b '((#\a . 1) (#\b . 2))) (mai-assoc #\z '((#\a . 1))) (mai-assoc 2.5 '((1 . a) (2.5 . b)))
        (mai-assoc "a" '(("a" . 1))) (mai-assoc nil '((nil . 1) (a . 2))) (mai-assoc 'a '(nil (a . 2))) (mai-assoc 1 nil))
  ((b . 2) nil (7 . b) nil (#\b . 2) nil (2.5 . b) nil (nil . 1) (a . 2) nil))
(deftest member-assoc-item-types.assoc-errors
  (list (handler-case (mai-assoc 1 '((1 . a) . 5)) (type-error () :type-error))
        (handler-case (mai-assoc 9 '((1 . a) . 5)) (type-error () :type-error))
        (handler-case (mai-assoc 1 '(5)) (type-error () :type-error))
        (handler-case (mai-assoc 1 7) (type-error () :type-error)))
  ((1 . a) :type-error :type-error :type-error))
(deftest member-assoc-item-types.assoc-values
  (list (mai-assoc 7 (list (cons (mai-vals 7) 'x))) (mai-assoc #\a (list (cons (mai-vals #\a) 'y))))
  ((7 . x) (#\a . y)))
