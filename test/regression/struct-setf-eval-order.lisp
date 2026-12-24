;;; (SETF (accessor place-form) value-form): the structure form is evaluated before the value form
;;; (CLHS 5.1.1.1), so a value form that assigns the variable the place names stores into the object the
;;; variable held before. The answers are those of SBCL.

(defstruct seo (v 0) (n 0 :type fixnum) (d 0d0 :type double-float))

(deftest struct-setf-eval-order.variable-reassigned-by-value-form
  (let* ((a (make-seo)) (c (make-seo)) (b a))
    (setf (seo-v b) (progn (setq b c) 5))
    (list (seo-v a) (seo-v c) (eq b c)))
  (5 0 t))

(deftest struct-setf-eval-order.raw-fixnum-and-double-slots
  (let* ((a (make-seo)) (c (make-seo)) (b a))
    (setf (seo-n b) (progn (setq b c) 7))
    (setf (seo-d b) (progn (setq b a) 2.5d0))
    (list (seo-n a) (seo-n c) (seo-d a) (seo-d c)))
  (7 0 0d0 2.5d0))

(deftest struct-setf-eval-order.place-subform-evaluated-once
  (let* ((a (make-seo)) (c (make-seo)) (objs (list a c)) (calls 0))
    (flet ((next () (incf calls) (pop objs)))
      (setf (seo-v (next)) (progn (incf calls 10) 9)))
    (list calls (seo-v a) (seo-v c) (length objs)))
  (11 9 0 1))

(deftest struct-setf-eval-order.subform-before-value-form
  (let ((log nil) (a (make-seo)))
    (setf (seo-v (progn (push :place log) a)) (progn (push :value log) 3))
    (list (reverse log) (seo-v a)))
  ((:place :value) 3))

(deftest struct-setf-eval-order.value-form-mentions-variable-without-assigning
  (let* ((a (make-seo :v 4)) (b a))
    (setf (seo-v b) (+ 1 (seo-v b)))
    (setf (seo-n b) (+ (seo-n b) (seo-v b)))
    (list (seo-v a) (seo-n a)))
  (5 5))

(deftest struct-setf-eval-order.result-is-the-stored-value
  (let* ((a (make-seo)) (c (make-seo)) (b a))
    (list (setf (seo-v b) (progn (setq b c) 6)) (seo-v a)))
  (6 6))

(deftest struct-setf-eval-order.other-places-agree
  (let* ((a (list 0)) (c (list 0)) (b a) (v1 (vector 0)) (v2 (vector 0)) (w v1)
         (h1 (make-hash-table)) (h2 (make-hash-table)) (h h1))
    (setf (car b) (progn (setq b c) 5))
    (setf (aref w 0) (progn (setq w v2) 6))
    (setf (gethash 1 h) (progn (setq h h2) 7))
    (list (car a) (car c) (aref v1 0) (aref v2 0) (gethash 1 h1) (gethash 1 h2)))
  (5 0 6 0 7 nil))
