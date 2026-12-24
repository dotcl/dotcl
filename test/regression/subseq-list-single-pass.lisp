;;; SUBSEQ of a list builds the new list in one pass over the cells: no intermediate array of the elements,
;;; no second walk to make a list of it. The answers, the errors and the fresh-ness of the copy are as before;
;;; the allocation is one cons per element and nothing else.

(defun ssl-bytes (fn)
  (funcall fn) (funcall fn)
  (/ (min-allocated-bytes-logged (lambda () (dotimes (i 100) (funcall fn)))) 100))

(defvar *ssl-big* (loop for i below 1000 collect i))

(defun ssl-sub100 () (subseq *ssl-big* 0 100))

(deftest subseq-list-single-pass.values
  (list (subseq '(a b c d e) 1 3)
        (subseq '(a b c d e) 0)
        (subseq '(a b c d e) 2)
        (subseq '(a b c d e) 5)
        (subseq '(a b c d e) 5 5)
        (subseq '(a b c d e) 2 2)
        (subseq '(a b c d e) 0 5)
        (subseq nil 0 0)
        (subseq nil 0)
        (subseq '(1 2 3) 1 nil))
  ((b c) (a b c d e) (c d e) nil nil nil (a b c d e) nil nil (2 3)))

(deftest subseq-list-single-pass.fresh-copy-keeps-elements
  (let* ((x (list 1)) (src (list x x 3))
         (sub (subseq src 0 2)))
    (list (eq (car sub) x) (eq sub src) (eq (cdr sub) (cdr src))
          (progn (setf (car sub) :changed) (car src))
          (length sub)))
  (t nil nil (1) 2))

(deftest subseq-list-single-pass.circular-list-with-end
  (let ((c (list 1 2 3)))
    (setf (cdr (last c)) c)
    (list (subseq c 0 7) (subseq c 2 5)))
  ((1 2 3 1 2 3 1) (3 1 2)))

(deftest subseq-list-single-pass.errors
  (flet ((err (thunk) (handler-case (progn (funcall thunk) :no-error) (error () :error))))
    (list (err (lambda () (subseq '(a b c) 0 4)))
          (err (lambda () (subseq '(a b c) 4)))
          (err (lambda () (subseq '(a b c) 2 1)))
          (err (lambda () (subseq '(a b c) -1 2)))
          (err (lambda () (subseq '(a b c) 0 3)))
          (err (lambda () (subseq '(a b . c) 0 3)))))
  (:error :error :error :error :no-error :error))

(deftest subseq-list-single-pass.long-list
  (let* ((l (loop for i below 100000 collect i))
         (s (subseq l 10 99990)))
    (list (length s) (first s) (car (last s))))
  (99980 10 99989))

(deftest-compiled-only subseq-list-single-pass.allocates-only-the-conses
  ;; 100 conses is 3200 B; the array of the elements and the second list made 4024 B before
  (let ((b (ssl-bytes #'ssl-sub100)))
    (< b 3500))
  t)
