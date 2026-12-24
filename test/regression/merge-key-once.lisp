;;; MERGE computes each element's :KEY once instead of re-evaluating it every comparison.

(deftest merge-key.once-per-element
  (let ((calls 0)
        (a (list (cons 0 'a) (cons 2 'b) (cons 4 'c)))
        (b (list (cons 1 'd) (cons 2 'e) (cons 3 'f))))
    (let ((r (merge 'list a b #'<
                    :key (lambda (x) (incf calls) (car x)))))
      (list (<= calls 6)
            (equal (mapcar #'car r) '(0 1 2 2 3 4))
            (equal (mapcar #'cdr r) '(a d b e f c)))))
  (t t t))

(deftest merge-key.symbol-designator-and-empty-input
  (list (merge 'list (list (cons 0 'b) (cons 2 'a)) (list (cons 1 'c))
               #'< :key 'car)
        (merge 'list nil (list 1 2) #'<
               :key (lambda (x) (declare (ignore x)) (error "unexpected key call"))))
  (((0 . b) (1 . c) (2 . a)) (1 2)))

;; Boundaries of the list fast path.
(defun %mko-outcome (thunk)
  (handler-case (list :value (funcall thunk))
    (type-error () :type-error)
    (error () :error)))

(deftest merge-key.stable-ties-and-argument-order
  (let ((log '()))
    (list (merge 'list (list (cons 1 'a1) (cons 2 'a2) (cons 2 'a3))
                 (list (cons 2 'b1) (cons 2 'b2) (cons 3 'b3))
                 #'< :key #'car)
          ;; the predicate gets the second sequence's key first
          (progn (merge 'list (list 1) (list 2)
                        (lambda (x y) (push (list x y) log) (< x y)))
                 log)))
  (((1 . a1) (2 . a2) (2 . a3) (2 . b1) (2 . b2) (3 . b3))
   ((2 1))))

(deftest merge-key.inputs-not-modified
  (let* ((a (list 1 3 5)) (b (list 2 4 6))
         (r (merge 'list a b #'<)))
    (list r a b))
  ((1 2 3 4 5 6) (1 3 5) (2 4 6)))

(deftest merge-key.empty-and-one-sided
  (list (merge 'list nil nil #'<)
        (merge 'list (list 1 2) nil #'<)
        (merge 'list nil (list 1 2) #'<)
        (merge 'list (list 5) (list 1 2 3) #'<)
        (merge 'list (list 1 2 3) (list 5) #'<))
  (nil (1 2) (1 2) (1 2 3 5) (1 2 3 5)))

(deftest merge-key.key-forms
  (list (merge 'list (list 3 1) (list 4 2) #'> :key nil)
        (merge 'list (list (list 1) (list 3)) (list (list 2)) #'< :key #'car)
        (merge 'list (list 1 3) (list 2) #'< :key (lambda (x) (values x :extra)))
        (merge 'list (list 1 3) (list 2) (lambda (a b) (values (< a b) :extra))))
  ((4 3 2 1) ((1) (2) (3)) (1 2 3) (1 2 3)))

(deftest merge-key.other-argument-shapes
  (list (merge 'list (vector 1 3) (list 2) #'<)
        (merge 'list (list 1 3) (vector 2) #'<)
        (coerce (merge 'vector (list 1 3) (list 2) #'<) 'list)
        (coerce (merge 'vector (vector 1 3) (vector 2) #'<) 'list))
  ((1 2 3) (1 2 3) (1 2 3) (1 2 3)))

(deftest merge-key.bad-arguments
  (list (%mko-outcome (lambda () (merge 'list (list 1 2) 5 #'<)))
        (%mko-outcome (lambda () (merge 'list 5 (list 1 2) #'<)))
        (%mko-outcome (lambda () (merge 'list (list 1 2) (list 3) 5)))
        (%mko-outcome (lambda () (merge 'list (list 1 2) (list 3) #'< :key 5)))
        (%mko-outcome (lambda () (merge 'list (list 1 "a") (list 2) #'<))))
  (:type-error :type-error :type-error :type-error :type-error))

(deftest merge-key.large-sorted
  (let* ((a (loop for i below 1000 collect (* 2 i)))
         (b (loop for i below 1000 collect (1+ (* 2 i))))
         (r (merge 'list a b #'<)))
    (list (length r) (equal r (loop for i below 2000 collect i))))
  (2000 t))
