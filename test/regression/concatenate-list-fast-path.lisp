;;; (CONCATENATE 'LIST A B [C]) of lists conses the result in one walk: no argument array, no type-name
;;; dispatch, no closure. The answers, the fresh copy of every argument, the errors and the shapes that
;;; take the general path are as before.

(defun clf-bytes (fn)
  (funcall fn) (funcall fn)
  (/ (min-allocated-bytes-logged (lambda () (dotimes (i 100) (funcall fn)))) 100))

(defvar *clf-a* (list 1 2 3 4 5 6 7 8))
(defvar *clf-b* (list 9 10 11 12 13 14 15 16))
(defun clf-two () (concatenate 'list *clf-a* *clf-b*))

(deftest concatenate-list-fast-path.values
  (list (concatenate 'list '(1 2) '(3 4))
        (concatenate 'list '(1 2) nil)
        (concatenate 'list nil '(3 4))
        (concatenate 'list nil nil)
        (concatenate 'list '(1) '(2) '(3))
        (concatenate 'list '(1) nil '(3))
        (concatenate 'list nil nil nil)
        (concatenate 'list '(a b c))
        (concatenate 'list)
        (concatenate 'list '(1) '(2) '(3) '(4)))
  ((1 2 3 4) (1 2) (3 4) nil (1 2 3) (1 3) nil (a b c) nil (1 2 3 4)))

(deftest concatenate-list-fast-path.every-argument-is-copied
  (let* ((a (list 1 2)) (b (list 3 4)) (r (concatenate 'list a b)))
    (setf (car r) :x (car (cddr r)) :y)
    (list a b r (eq (cddr r) b) (eq r a)))
  ((1 2) (3 4) (:x 2 :y 4) nil nil))

(deftest concatenate-list-fast-path.other-sequences-take-the-general-path
  (equalp (list (concatenate 'list '(1 2) #(3 4))
        (concatenate 'list "ab" '(1))
        (concatenate 'list #(1) '(2) "c")
        (concatenate 'vector '(1 2) '(3))
        (concatenate 'string "ab" '(#\c))
        (concatenate '(or null cons) '(1) '(2)))
          '((1 2 3 4) (#\a #\b 1) (1 2 #\c) #(1 2 3) "abc" (1 2)))
  t)

(deftest concatenate-list-fast-path.errors
  (flet ((err (thunk) (handler-case (progn (funcall thunk) :no-error) (error () :error))))
    (list (err (lambda () (concatenate 'list '(1 2 . 3) '(4))))
          (err (lambda () (concatenate 'list '(1) '(2 . 3))))
          (err (lambda () (concatenate 'list '(1) 5)))
          (err (lambda () (concatenate 'list '(1) '(2) '(3 . 4))))))
  (:error :error :error :error))

(deftest concatenate-list-fast-path.long-lists
  (let* ((a (loop for i below 50000 collect i)) (b (loop for i below 50000 collect (- i)))
         (r (concatenate 'list a b a)))
    (list (length r) (nth 49999 r) (nth 50000 r) (nth 100000 r) (car (last r))))
  (150000 49999 0 0 49999))

(deftest-compiled-only concatenate-list-fast-path.allocates-only-the-conses
  ;; 16 conses are 512 B; the argument array and the closure made it 552 B before
  (< (clf-bytes #'clf-two) 530)
  t)
