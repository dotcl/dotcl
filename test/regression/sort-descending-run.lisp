;;; SORT and STABLE-SORT of a list that is already in descending order under the predicate: the result
;;; is the same as for any other order, stability and the number of key calls are kept.

(defun %sd-sorted-p (l pred)
  (loop for (a b) on l while b never (funcall pred b a)))

(defun %sd-iota (n) (loop for i from 1 to n collect i))

(deftest sort-descending-run.basic
  (let ((l (reverse (%sd-iota 100))))
    (list (equal (sort (copy-list l) #'<) (%sd-iota 100))
          (equal (stable-sort (copy-list l) #'<) (%sd-iota 100))
          (equal (sort (copy-list l) #'>) l)))
  (t t t))

(deftest sort-descending-run.small
  (list (sort nil #'<) (sort (list 1) #'<) (sort (list 2 1) #'<) (sort (list 1 2) #'<)
        (sort (list 3 2 1 2) #'<) (sort (list 3 2 2 1) #'<) (coerce (sort (vector 3 2 1) #'<) (quote list)))
  (nil (1) (1 2) (1 2) (1 2 2 3) (1 2 2 3) (1 2 3)))

(deftest sort-descending-run.stable-with-ties
  (stable-sort (list '(5 . a) '(4 . b) '(4 . c) '(3 . d) '(2 . e) '(2 . f) '(1 . g)) #'< :key #'car)
  ((1 . g) (2 . e) (2 . f) (3 . d) (4 . b) (4 . c) (5 . a)))

(deftest sort-descending-run.key-called-once-per-element
  (let* ((calls 0)
         (r (sort (reverse (%sd-iota 50)) #'< :key (lambda (x) (incf calls) x))))
    (list (equal r (%sd-iota 50)) calls))
  (t 50))

(deftest sort-descending-run.strings
  (sort (list "e" "d" "c" "b" "a") #'string< :key #'identity)
  ("a" "b" "c" "d" "e"))

(deftest sort-descending-run.predicate-error
  (let ((n 0))
    (list (handler-case (sort (list 5 4 3 2 1) (lambda (a b) (declare (ignore a b)) (incf n) (error "boom")))
            (error () :error))
          n))
  (:error 1))

(deftest sort-descending-run.non-strict-predicate
  (list (%sd-sorted-p (sort (list 5 4 4 3 3 3 1) #'<=) #'<)
        (sort (list 3 3 3) #'>=)
        (sort (list 5 4 3 3 1) #'>=))
  (t (3 3 3) (5 4 3 3 1)))

(deftest sort-descending-run.mixed-inputs
  (let ((state 7) (bad '()))
    (dotimes (trial 300)
      (let* ((n (mod trial 40))
             (l (loop repeat n collect (progn (setf state (mod (+ (* state 1103515245) 12345) 2147483648))
                                              (mod (floor state 16) 8))))
             (input (case (mod trial 3) (0 (sort (copy-list l) #'>)) (1 (sort (copy-list l) #'<)) (t l)))
             (r (sort (copy-list input) #'<)))
        (unless (and (= (length r) n) (%sd-sorted-p r #'<) (equal (sort (copy-list l) #'<) r))
          (push trial bad))))
    bad)
  nil)

(deftest sort-descending-run.question-count
  ;; a strictly descending list is answered with n - 1 questions; a random one is not slowed by more than one
  (let ((calls 0))
    (sort (reverse (%sd-iota 1000)) (lambda (a b) (incf calls) (< a b)))
    (<= calls 999))
  t)
