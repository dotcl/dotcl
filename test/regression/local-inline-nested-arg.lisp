;;; A call of a substituted local function inside an ARGUMENT of a call of the same function is
;;; substituted too (the argument is not part of the body being substituted). The values, the order
;;; of evaluation and the cases where the body reaches itself must not change.

(defun lina-order (n)
  (let ((log '()))
    (flet ((tag (x) (push x log) x)
           (add (a b) (declare (fixnum a b)) (+ a b)))
      (declare (inline tag add))
      (list (add (tag 1) (add (tag 2) (tag 3))) (nreverse log)
            n))))

(defun lina-nest3 (n)
  (flet ((add (a b) (declare (fixnum a b)) (+ a b)))
    (add (add n 1) (add (add n 2) (add n 3)))))

(defun lina-deep (n)
  (flet ((add (a b) (declare (fixnum a b)) (+ a b)))
    (add 10 (* 2 (+ 1 (add n 1))))))

(defun lina-labels-rec (n)
  (labels ((f (k) (declare (fixnum k)) (if (< k 2) k (+ (f (- k 1)) (f (- k 2))))))
    (f (f n))))

(defun lina-mutual (n)
  (labels ((ev (k) (if (= k 0) t (od (- k 1))))
           (od (k) (if (= k 0) nil (ev (- k 1)))))
    (list (ev n) (od n) (ev (if (od n) 4 3)))))

(defun lina-escape (n)
  (flet ((add (a b) (declare (fixnum a b)) (+ a b)))
    (list (add (add n 1) 2) (funcall #'add n 5) (mapcar (lambda (x) (add x (add x 1))) (list 1 2)))))

(defun lina-handler (n)
  (flet ((safe-div (a b) (handler-case (floor a b) (division-by-zero () -1))))
    (list (safe-div (safe-div n 2) 1) (safe-div (safe-div n 0) 3))))

(defvar *lina-dyn* 0)
(defun lina-special (n)
  (flet ((peek (x) (+ x *lina-dyn*)))
    (let ((*lina-dyn* 100))
      (list (peek (peek n)) (let ((*lina-dyn* 1000)) (peek (peek n)))))))

(defun lina-mv (n)
  (flet ((two (a) (values a (1+ a))))
    (list (multiple-value-list (two (two n)))
          (multiple-value-list (two (nth-value 1 (two n)))))))

(defun lina-tail (n acc)
  (labels ((loop-it (k a) (declare (fixnum k a)) (if (= k 0) a (loop-it (- k 1) (+ a (+ k 1))))))
    (loop-it n acc)))

(deftest local-inline-nested-arg.values
  (list (lina-order 0) (lina-nest3 4) (lina-deep 5)
        (lina-labels-rec 5) (lina-mutual 5) (lina-escape 3)
        (lina-handler 9) (lina-special 1) (lina-mv 1) (lina-tail 100000 0))
  ((6 (1 2 3) 0) 18 24 5 (nil t t) (6 8 (3 5))
   (4 -1) (201 2001) ((1 2) (2 3)) 5000150000))

(setf dotcl:*save-sil* t)
(defun lina-shape (n)
  (flet ((add (a b) (declare (fixnum a b)) (+ a b)))
    (add (add n 1) (add (add n 2) (add n 3)))))
(setf dotcl:*save-sil* nil)

(deftest-compiled-only local-inline-nested-arg.no-call-left
  (not (search "Invoke" (%flat-text (dotcl:function-sil #'lina-shape))))
  t)
