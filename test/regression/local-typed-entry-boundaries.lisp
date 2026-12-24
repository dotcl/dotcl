;;; Local LABELS / FLET functions with declared types: the shapes a typed entry has to keep working.

(defun %ltb (thunk)
  (handler-case (funcall thunk)
    (type-error () :type-error)))

(defun %ltb-tail (n) (declare (fixnum n))
  (labels ((f (k acc) (declare (fixnum k acc)) (if (= k 0) acc (f (- k 1) (+ acc 1))))) (f n 0)))
(defun %ltb-nontail (n) (declare (fixnum n))
  (labels ((f (k) (declare (fixnum k)) (if (= k 0) 0 (+ 1 (f (- k 1)))))) (f n)))
(defun %ltb-mutual (n) (declare (fixnum n))
  (labels ((ev (k) (declare (fixnum k)) (if (= k 0) t (od (- k 1))))
           (od (k) (declare (fixnum k)) (if (= k 0) nil (ev (- k 1)))))
    (list (ev n) (od n))))

(deftest local-typed-entry-boundaries.depth
  (list (%ltb-tail 5000000) (%ltb-nontail 10000) (%ltb-mutual 10) (%ltb-mutual 11) (%ltb-mutual 50001))
  (5000000 10000 (t nil) (nil t) (nil t)))

(defun %ltb-big (n) (declare (fixnum n))
  (labels ((f (k) (declare (fixnum k)) (the fixnum (if (<= k 1) 1 (* k (f (- k 1))))))) (f n)))
(defun %ltb-big-generic (n)
  (labels ((f (k) (if (<= k 1) 1 (* k (f (- k 1)))))) (f n)))
(defun %ltb-arg (x) (labels ((f (k) (declare (fixnum k)) (+ k 1))) (f x)))
(defun %ltb-dbl (x) (labels ((f (v) (declare (double-float v)) (* v 2d0))) (f x)))
(defun %ltb-list (l) (labels ((f (x) (declare (list x)) (if x (+ 1 (f (cdr x))) 0))) (f l)))

(deftest local-typed-entry-boundaries.declared-types-checked
  (mapcar (lambda (thunk) (%ltb thunk))
          (list (lambda () (%ltb-big 20)) (lambda () (%ltb-big 21)) (lambda () (%ltb-big-generic 21))
                (lambda () (%ltb-arg 41)) (lambda () (%ltb-arg "x")) (lambda () (%ltb-arg 1.5))
                (lambda () (%ltb-arg (expt 10 30)))
                (lambda () (%ltb-dbl 1.5d0)) (lambda () (%ltb-dbl 3))
                (lambda () (%ltb-list '(1 2 3))) (lambda () (%ltb-list 5))))
  (2432902008176640000 :type-error 51090942171709440000 42 :type-error :type-error :type-error 3.0d0
   :type-error 3 :type-error))

(defun %ltb-mv (n) (declare (fixnum n))
  (flet ((f (k) (declare (fixnum k)) (if (> k 0) (values k 7) (values))))
    (list (multiple-value-list (f n)) (multiple-value-list (f 0)))))
(defun %ltb-nil (n) (declare (fixnum n))
  (flet ((f (k) (declare (fixnum k)) (when (> k 5) k))) (list (f n) (f 1))))
(defun %ltb-exit (n) (declare (fixnum n))
  (block out (labels ((f (k) (declare (fixnum k)) (if (= k 3) (return-from out :hit) (f (+ k 1))))) (f n))))
(defvar *ltb-special* 5)
(defun %ltb-special (n) (declare (fixnum n))
  (flet ((f (k) (declare (fixnum k)) (+ k *ltb-special*))) (let ((*ltb-special* 100)) (f n))))
(defun %ltb-shadow (n) (declare (fixnum n))
  (flet ((f (k) (declare (fixnum k)) (+ k 1)))
    (flet ((f (k) (declare (fixnum k)) (* (f k) 2))) (f n))))
(defun %ltb-optional (n)
  (flet ((f (k &optional (j 3)) (declare (fixnum k j)) (+ k j))) (list (f n) (f n 1))))
(defun %ltb-many (a b c d e f g h) (declare (fixnum a b c d e f g h))
  (labels ((s (a b c d e f g h) (declare (fixnum a b c d e f g h)) (+ a b c d e f g h))) (s a b c d e f g h)))
(defun %ltb-escape (n) (declare (fixnum n))
  (labels ((f (k) (declare (fixnum k)) (if (< k 2) k (+ (funcall (function f) (- k 1)) (f (- k 2))))))
    (mapcar #'f (list n 5 6))))
(defun %ltb-closure (n)
  (let ((c 0)) (labels ((f (k) (declare (fixnum k)) (incf c k) (if (= k 0) c (f (- k 1))))) (f n))))

(deftest local-typed-entry-boundaries.shapes
  (list (%ltb-mv 3) (%ltb-nil 10) (%ltb-exit 0) (%ltb-exit 2) (%ltb-special 1) (%ltb-shadow 4)
        (%ltb-optional 1) (%ltb-many 1 2 3 4 5 6 7 8) (%ltb-escape 10) (%ltb-closure 10))
  (((3 7) nil) (10 nil) :hit :hit 101 10 (4 2) 36 (55 5 8) 55))
