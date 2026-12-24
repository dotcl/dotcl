;;; A structure with no slots allocates no slot array of its own: every one shares
;;; the same empty array, so an instance costs the object alone (48 bytes), not
;;; the object plus a 24-byte array.

(defstruct zs-empty)
(defstruct zs-one a)

(defun zs-bytes-per-make (thunk n)
  (/ (min-allocated-bytes-logged (lambda () (dotimes (i n) (funcall thunk)))) n 1.0))

(defvar *zs-keep* nil)

(deftest-compiled-only struct-zero-slots.no-array-per-instance
  (progn
    (zs-bytes-per-make (lambda () (setq *zs-keep* (make-zs-empty))) 1000)
    (< (zs-bytes-per-make (lambda () (setq *zs-keep* (make-zs-empty))) 100000) 56))
  t)

(deftest struct-zero-slots.still-a-structure
  (let ((a (make-zs-empty)) (b (make-zs-empty)))
    (list (zs-empty-p a) (eq a b) (equalp a b) (typep a 'zs-empty)))
  (t nil t t))
