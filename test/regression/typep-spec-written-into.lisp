;;; TYPEP builds a test for a compound specifier once per cons. A specifier made with LIST can be written into
;;; afterwards: the answer is that of what the list holds now.

(deftype tsw-index (n) `(integer 0 (,n)))
(deftype tsw-member (&rest xs) `(member ,@xs))

(declaim (notinline tsw-typep))
(defun tsw-typep (x spec) (typep x spec))

;; Three tests each time, so that the specifier is one TYPEP has recorded.
(defmacro tsw-answers (x spec &body change)
  `(let ((s ,spec))
     (list (tsw-typep ,x s) (tsw-typep ,x s) (tsw-typep ,x s)
           (progn ,@change (tsw-typep ,x s))
           (tsw-typep ,x s))))

(deftest typep-spec-written-into.deftype-bound
  (tsw-answers 50 (list 'tsw-index 10) (setf (second s) 100))
  (nil nil nil t t))

(deftest typep-spec-written-into.deftype-rest
  (tsw-answers 3 (list 'tsw-member 1 2) (nconc s (list 3)))
  (nil nil nil t t))

(deftest typep-spec-written-into.shortened
  (tsw-answers 2 (list 'tsw-member 1 2) (setf (cddr s) nil))
  (t t t nil nil))

(deftest typep-spec-written-into.integer-bound
  (tsw-answers 50 (list 'integer 0 10) (setf (third s) 100))
  (nil nil nil t t))

(deftest typep-spec-written-into.nested
  (tsw-answers 2 (list 'or (list 'member 1) 'null) (setf (second (second s)) 2))
  (nil nil nil t t))

(deftest typep-spec-written-into.nested-deftype
  (tsw-answers 3 (list 'or (list 'tsw-member 1 2) 'null) (nconc (second s) (list 3)))
  (nil nil nil t t))

(deftest typep-spec-written-into.typecase-constant
  (flet ((f (x) (typecase x ((tsw-index 100) :in) (t :out))))
    (list (f 50) (f 50) (f 50) (f 200)))
  (:in :in :in :out))

;; A DEFTYPE defined again is followed for a specifier already recorded.
(deftype tsw-redefined (n) `(integer 0 ,n))

(deftest typep-spec-written-into.redefined
  (tsw-answers 5 (list 'tsw-redefined 10)
    (eval '(deftype tsw-redefined (n) (declare (ignore n)) '(integer 0 1))))
  (t t t nil nil))

;; Circular lists as elements and arguments.
(defvar *tsw-circle* (let ((x (list 1))) (setf (cdr x) x) x))

(deftest typep-spec-written-into.circular
  (let ((m (list 'member *tsw-circle*))
        (d (list 'tsw-member *tsw-circle* 5)))
    (list (tsw-typep *tsw-circle* m) (tsw-typep *tsw-circle* m) (tsw-typep *tsw-circle* m) (tsw-typep 1 m)
          (tsw-typep 5 d) (tsw-typep 5 d) (tsw-typep *tsw-circle* d) (tsw-typep 6 d)))
  (t t t nil t t t nil))

;; A specifier too large to be watched is interpreted each time.
(deftest typep-spec-written-into.long
  (let ((s (cons 'member (loop for i below 10000 collect i))))
    (list (tsw-typep 9999 s) (tsw-typep 9999 s) (tsw-typep 9999 s)
          (progn (setf (car (last s)) -1) (tsw-typep 9999 s))))
  (t t t nil))

(deftest-compiled-only typep-spec-written-into.no-allocation
  (let ((s (list 'tsw-index 10)))
    (tsw-typep 5 s)
    (tsw-typep 5 s)
    (tsw-typep 5 s)
    (< (min-allocated-bytes (lambda () (dotimes (k 10000) (tsw-typep 5 s)))) 100000))
  t)
