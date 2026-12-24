;;; UNWIND-PROTECT answers the values of the protected form, whatever the cleanup does to the multiple-value state
;;; and whoever asked: a call that wants one value, MULTIPLE-VALUE-BIND, MULTIPLE-VALUE-LIST, a tail call, APPLY.

(defvar *uv-log* nil)
(defun uv-values (n) (case n (0 (values)) (1 1) (2 (values 1 2)) (3 (values 1 2 3)) (t (values 1 2 3 4 5 6 7 8 9 10))))
(defun uv-cleanup-values () (values :c1 :c2 :c3))

(defun uv-plain (n) (unwind-protect (uv-values n) (push :cleanup *uv-log*)))
(defun uv-noisy (n) (unwind-protect (uv-values n) (uv-cleanup-values) (push :cleanup *uv-log*)))
(defun uv-single (n) (unwind-protect (if (eql n 1) 1 (uv-values n)) nil))
(defun uv-literal () (unwind-protect (values 7 8) (uv-cleanup-values)))
(defun uv-tail (n) (uv-noisy n))
(defun uv-let (n) (let ((x (uv-noisy n))) x))

(deftest unwind-protect-values.one-value-wanted
  (list (uv-plain 1) (uv-plain 2) (uv-plain 0) (uv-noisy 3) (uv-single 1) (uv-literal) (uv-let 2)
        (let ((r (list (uv-plain 2) (uv-noisy 3)))) r))
  (1 1 nil 1 1 7 1 (1 1)))

(deftest unwind-protect-values.all-values-wanted
  (list (multiple-value-list (uv-plain 0)) (multiple-value-list (uv-plain 1)) (multiple-value-list (uv-plain 2))
        (multiple-value-list (uv-noisy 3)) (multiple-value-list (uv-noisy 10)) (multiple-value-list (uv-literal))
        (multiple-value-list (uv-tail 2)) (multiple-value-list (uv-single 3)))
  (nil (1) (1 2) (1 2 3) (1 2 3 4 5 6 7 8 9 10) (7 8) (1 2) (1 2 3)))

(deftest unwind-protect-values.bind-and-call-forms
  (list (multiple-value-bind (a b c) (uv-noisy 3) (list a b c))
        (multiple-value-bind (a b) (uv-noisy 1) (list a b))
        (multiple-value-call #'list (uv-noisy 2) (uv-plain 1))
        (apply #'list (multiple-value-list (uv-noisy 2)))
        (nth-value 1 (uv-noisy 2))
        (progn (uv-noisy 3) :ignored))
  ((1 2 3) (1 nil) (1 2 1) (1 2) 2 :ignored))

(deftest unwind-protect-values.cleanup-runs-once-each-time
  (progn (setf *uv-log* nil)
         (uv-plain 1) (uv-noisy 2) (multiple-value-list (uv-plain 3))
         (length *uv-log*))
  3)

(deftest unwind-protect-values.cleanup-that-leaves
  (list (block b (unwind-protect (uv-values 2) (return-from b :from-cleanup)))
        (catch 'k (unwind-protect (uv-values 3) (throw 'k :thrown)))
        (multiple-value-list (block b (unwind-protect (uv-values 2) (return-from b (values :a :b)))))
        (block b (unwind-protect (return-from b :body) (push :ran *uv-log*)))
        (multiple-value-list (block b (unwind-protect (return-from b (values 4 5 6)) nil))))
  (:from-cleanup :thrown (:a :b) :body (4 5 6)))

(deftest unwind-protect-values.nested
  (list (multiple-value-list (unwind-protect (unwind-protect (uv-values 3) (uv-cleanup-values)) (uv-cleanup-values)))
        (unwind-protect (unwind-protect (uv-values 2) nil) nil)
        (multiple-value-list (unwind-protect (values) nil)))
  ((1 2 3) 1 nil))
