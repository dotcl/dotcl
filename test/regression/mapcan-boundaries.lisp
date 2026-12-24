;;; MAPCAN with a literal lambda opens into a loop that links the pieces with a tail pointer. What it
;;; returns, which piece is destroyed and which errors it signals are those of the function call
;;; (expected values agree with SBCL 2.6.8).

(defun %mcb-1 (xs) (mapcan (lambda (x) (list x)) xs))
(defun %mcb-2 (xs) (mapcan (lambda (x) (list x x)) xs))
(defun %mcb-3 (xs) (mapcan (lambda (x) (if (oddp x) (list x) nil)) xs))
(defun %mcb-4 (xs) (mapcan (lambda (x) (if (= x 2) 5 (list x))) xs))
(defun %mcb-5 (xs) (mapcan (lambda (x) (if (= x 1) 5 (list x))) xs))
(defun %mcb-6 (xs) (mapcan (lambda (x) (values (list x) :ignored)) xs))
(defun %mcb-7 (xs) (mapcan (lambda (x) (declare (ignore x)) (values)) xs))
(defun %mcb-8 (xs ys) (mapcan (lambda (x y) (list (+ x y))) xs ys))
(defun %mcb-9 (xs ys) (mapcan (lambda (x y) (list x y)) xs ys))
(defun %mcb-12 (xs) (mapcan (lambda (x) (cons x x)) xs))
(defun %mcb-13 (xs) (mapcan (lambda (x) (list* x x 3)) xs))
(defun %mcb-15 (xs) (mapcan (lambda (x) (list (list x))) xs))
(defun %mcb-shadow (xs) (flet ((list (x) (cons x (cons x nil)))) (mapcan (lambda (x) (list x)) xs)))
(defun %mcb-shadow-labels (xs) (labels ((list (x) (cons x (cons x nil)))) (mapcan (lambda (x) (list x)) xs)))
(defun %mcb-22 (xs) (let ((l (list 1 2 3)) (m (list 4))) (list (mapcan (lambda (x) (if (= x 0) l m)) xs) l m)))
(defun %mcb-23 (xs) (mapcan (lambda (x) (if (= x 3) nil (list x))) xs))
(defun %mcb-err (thunk) (handler-case (funcall thunk) (type-error () :type-error)))

(deftest mapcan-boundaries.singleton-pieces
  (list (%mcb-1 (list 1 2 3)) (%mcb-1 nil) (%mcb-1 (list 1)) (%mcb-15 (list 1 2))
        (%mcb-6 (list 1 2)) (%mcb-8 (list 1 2) (list 10 20 30)) (%mcb-8 (list 1 2 3) (list 10 20))
        (%mcb-8 nil (list 1)) (%mcb-9 (list 1 2) (list 3 4)))
  ((1 2 3) nil (1) ((1) (2)) (1 2) (11 22) (11 22) nil (1 3 2 4)))

(deftest mapcan-boundaries.general-pieces
  (list (%mcb-2 (list 1 2 3)) (%mcb-3 (list 1 2 3 4 5)) (%mcb-3 (list 2 4)) (%mcb-7 (list 1 2))
        (%mcb-12 (list 1 2)) (%mcb-13 (list 1 2)) (%mcb-23 (list 1 2 3)) (%mcb-23 (list 3 3)) (%mcb-23 (list 3 1)))
  ((1 1 2 2 3 3) (1 3 5) nil nil (1 2 . 2) (1 1 2 2 . 3) (1 2) nil (1)))

(deftest mapcan-boundaries.atom-pieces
  (list (%mcb-err (lambda () (%mcb-4 (list 1 2 3)))) (%mcb-4 (list 2)) (%mcb-err (lambda () (%mcb-4 (list 2 2))))
        (%mcb-5 (list 1)) (%mcb-err (lambda () (%mcb-5 (list 1 2)))) (%mcb-5 (list 2 1)))
  (:type-error 5 :type-error 5 :type-error (2 . 5)))

(deftest mapcan-boundaries.shared-structure-is-destroyed
  (let ((r (%mcb-22 (list 0 1))))
    (list (first r) (eq (second r) (first r)) (eq (third r) (nthcdr 3 (first r)))))
  ((1 2 3 4) t t))

(deftest mapcan-boundaries.local-list-function-is-not-the-global-one
  (list (%mcb-shadow (list 1 2)) (%mcb-shadow-labels (list 1 2)))
  ((1 1 2 2) (1 1 2 2)))

(deftest mapcan-boundaries.dotted-and-non-list-inputs
  (list (%mcb-err (lambda () (%mcb-1 (cons 1 (cons 2 3))))) (%mcb-err (lambda () (%mcb-1 5))))
  (:type-error :type-error))
