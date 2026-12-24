;;; TYPEP against a compound specifier built afresh at each call (the bounds change per call) or written as a constant of the code:
;;; the answers are those of interpreting the specifier every time, whatever the order and number of calls, and many fresh
;;; specifiers do not change the answers for the constants met in between.

(declaim (notinline tfs-dyn tfs-const tfs-or tfs-deftype))
(defun tfs-dyn (x lo hi) (typep x (list 'integer lo hi)))
(defun tfs-const (x) (typep x '(integer 10 20)))
(defun tfs-or (x n) (typep x (list 'or 'null (list 'integer 0 n) (list 'member :a n))))
(deftype tfs-in (lo hi) `(integer ,lo ,hi))
(defun tfs-deftype (x lo hi) (typep x (list 'tfs-in lo hi)))

(deftest typep-fresh-spec.dynamic-bounds
  (loop for i from 0 below 200
        always (eq (tfs-dyn i 10 (+ 10 (mod i 7))) (and (<= 10 i (+ 10 (mod i 7))) t)))
  t)
(deftest typep-fresh-spec.edges
  (list (tfs-dyn 0 0 0) (tfs-dyn -1 0 0) (tfs-dyn 1 0 0) (tfs-dyn (expt 2 62) 0 (expt 2 62)) (tfs-dyn (expt 2 70) 0 (expt 2 70))
        (tfs-dyn (1+ (expt 2 70)) 0 (expt 2 70)) (tfs-dyn 1.5 0 10) (tfs-dyn "a" 0 10))
  (t nil nil t t nil nil nil))
(deftest typep-fresh-spec.constant-between-fresh
  (let ((r nil))
    (dotimes (i 5000)
      (let ((a (tfs-const 15)) (b (tfs-const 25)) (c (tfs-dyn i 0 2500)))
        (unless (and a (not b) (eq c (< i 2501))) (push i r))))
    r)
  nil)
(deftest typep-fresh-spec.nested-fresh
  (list (tfs-or nil 5) (tfs-or 3 5) (tfs-or 9 5) (tfs-or :a 5) (tfs-or 5 5) (tfs-or :b 5))
  (t t nil t t nil))
(deftest typep-fresh-spec.deftype-head
  (list (tfs-deftype 5 1 9) (tfs-deftype 0 1 9) (tfs-deftype 9 1 9) (tfs-deftype 10 1 9))
  (t nil t nil))
(deftest typep-fresh-spec.invalid-still-signals
  (list (handler-case (typep 1 (list 'integer 1.5 7)) (error () :error))
        (handler-case (typep 1 (list 'vector 5 1.5)) (error () :error))
        (handler-case (typep 1 (list 'cons 0)) (error () :error)))
  (:error :error :error))
(deftest typep-fresh-spec.many-then-allocate
  (progn (dotimes (i 20000) (tfs-dyn i 0 (+ i 1)))
         (let ((l nil)) (dotimes (i 1000) (push (make-list 10) l)) (length l)))
  1000)
