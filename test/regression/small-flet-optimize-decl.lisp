;;; A small local function whose DECLARE carries an OPTIMIZE specifier is substituted at its call sites like one without: the
;;; arguments are evaluated once and in order, the declared types are still checked, and the values are unchanged.

(declaim (notinline sfo-add sfo-order sfo-type sfo-untyped sfo-capture sfo-twice sfo-labels))

(defun sfo-add (a b)
  (flet ((f (x y) (declare (fixnum x y) (optimize (speed 3) (safety 1))) (+ x y)))
    (list (f a b) (f 1 2) (f (f a 1) b))))

(defun sfo-order (n)
  (let ((log nil))
    (flet ((f (x y) (declare (optimize (speed 1))) (list x y))
           (note (v) (push v log) v))
      (list (f (note n) (note (+ n 1))) (nreverse log)))))

(defun sfo-type (v)
  (flet ((f (x) (declare (fixnum x) (optimize (safety 1))) (* x 2)))
    (handler-case (f v) (type-error () :type-error))))

(defun sfo-untyped (x y)
  (flet ((pick (a b) (declare (optimize (speed 1))) (if (< a b) a b)))
    (list (pick x y) (pick y x) (pick x x))))

(defun sfo-capture (k)
  (flet ((f (x) (declare (optimize (speed 1))) (+ x k)))
    (setq k (+ k 1))
    (list (f 1) (f 2))))

(defun sfo-twice (n)
  (let ((count 0))
    (flet ((f (x) (declare (optimize (debug 1))) (incf count) (* x x)))
      (list (f n) (f (f n)) count))))

(defun sfo-labels (n)
  (labels ((fact (k) (declare (optimize (speed 1))) (if (< k 2) 1 (* k (fact (1- k))))))
    (fact n)))

(deftest small-flet-optimize.add (sfo-add 3 4) (7 3 8))
(deftest small-flet-optimize.add-large
  (sfo-add (expt 2 40) (expt 2 41))
  (3298534883328 3 3298534883329))
(deftest small-flet-optimize.order (sfo-order 5) ((5 6) (5 6)))
(deftest small-flet-optimize.type
  (list (sfo-type 21) (sfo-type "x") (sfo-type 1.5) (sfo-type (expt 2 70)))
  (42 :type-error :type-error :type-error))
(deftest small-flet-optimize.untyped
  (list (sfo-untyped 3 9) (sfo-untyped 2.5 1) (sfo-untyped (expt 2 70) 5))
  ((3 3 3) (1 1 2.5) (5 5 1180591620717411303424)))
(deftest small-flet-optimize.capture (sfo-capture 10) (12 13))
(deftest small-flet-optimize.twice (sfo-twice 3) (9 81 3))
(deftest small-flet-optimize.labels (sfo-labels 6) 720)
