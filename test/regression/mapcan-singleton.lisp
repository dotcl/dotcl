;;; MAPCAN links singleton (LIST FORM) pieces directly.

(setf dotcl:*save-sil* t)

(defun %mcs-singleton (xs)
  (mapcan (lambda (x) (list x)) xs))

(defun %mcs-general (xs)
  (mapcan (lambda (x) (list x x)) xs))

(deftest mcs.result
  (list (mapcan (lambda (x) (list x)) '(1 2 3))
        (mapcan (lambda (x y) (list (+ x y))) '(1 2) '(10 20 30))
        (mapcan (lambda (x) (list (list x))) '(a b)))
  ((1 2 3) (11 22) ((a) (b))))

(deftest mcs.general-pieces
  (list (mapcan (lambda (x) (list x x)) '(1 2 3))
        (mapcan (lambda (x) (if (evenp x) nil (list x))) '(1 2 3 4))
        (handler-case (mapcan (lambda (x) (if (= x 1) 5 (list x))) '(1 2))
          (type-error () :type-error)))
  ((1 1 2 2 3 3) (1 3) :type-error))

(deftest mcs.nonliteral-function
  (let ((fn (lambda (x) (list x))))
    (list (mapcan fn '(1 2 3))
          (mapcan (lambda (x) (declare (ignore x)) nil) '(1 2))))
  ((1 2 3) nil))

(deftest-emitting-only mcs.sil-links-singleton-pieces-directly
  (let ((s (%flat-text (dotcl:function-sil #'%mcs-singleton)))
        (g (%flat-text (dotcl:function-sil #'%mcs-general))))
    (list (and (search "Runtime.MakeCons" s) t)
          (search "Runtime.Last" s)
          (search "Runtime.IsConsObject" s)
          (and (search "Runtime.Last" g) t)))
  (t nil nil t))

(setf dotcl:*save-sil* nil)
