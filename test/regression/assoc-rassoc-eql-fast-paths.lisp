;;; ASSOC / RASSOC with the default EQL test: a character item (compared by code), an item that EQL
;;; compares by identity (symbols, conses, strings), and the numbers, over lists with NIL entries.

(deftest assoc-rassoc-eql-fast-paths.char-item
  (let ((al (list (cons #\a 1) nil (cons (code-char 98) 2) (cons #\c (code-char 100)) (cons 3 4))))
    (list (assoc #\b al) (assoc (code-char 99) al) (assoc #\z al) (assoc 3 al)
          (rassoc #\d al) (rassoc (char-downcase #\D) al) (rassoc 2 al) (rassoc #\q al)
          (assoc #\a nil) (rassoc #\a nil)))
  ((#\b . 2) (#\c . #\d) nil (3 . 4)
   (#\c . #\d) (#\c . #\d) (#\b . 2) nil nil nil))

(deftest assoc-rassoc-eql-fast-paths.identity-items
  (let* ((s "str") (c (list 1)) (al (list (cons 'a 1) (cons s 2) (cons c 3) (cons :k 'v))))
    (list (assoc 'a al) (assoc s al) (assoc (copy-seq s) al) (assoc c al) (assoc (list 1) al) (assoc :k al)
          (rassoc 'v al) (rassoc 3 al) (rassoc 'zz al)))
  ((a . 1) ("str" . 2) nil ((1) . 3) nil (:k . v) (:k . v) ((1) . 3) nil))

(deftest assoc-rassoc-eql-fast-paths.numbers-and-errors
  (list (assoc 2.5 '((1 . a) (2.5 . b))) (assoc 1/2 '((1/2 . x))) (rassoc 1.5d0 '((a . 1.5d0)))
        (assoc 2 '((1 . a) (2 . b)) :test #'=) (assoc #\a '((#\A . 1)) :test #'char-equal)
        (handler-case (assoc #\a '(1 2)) (type-error () :type-error))
        (handler-case (rassoc #\a '(1 2)) (type-error () :type-error))
        (handler-case (assoc 'a '((b . 1) . 5)) (type-error () :type-error))
        (handler-case (rassoc #\a '((b . #\c) . 5)) (type-error () :type-error)))
  ((2.5 . b) (1/2 . x) (a . 1.5d0) (2 . b) (#\A . 1) :type-error :type-error :type-error :type-error))
