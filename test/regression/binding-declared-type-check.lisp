;;; A type declaration on a LET / LET* / MULTIPLE-VALUE-BIND / DESTRUCTURING-BIND / &AUX variable is
;;; checked when the value is bound (at the default safety), as it is for a lambda parameter.
;;; Values that fit the declaration, NIL and 0 inits, missing optional parts and (SAFETY 0) pass.

(defun bdt-let (x) (let ((a x)) (declare (type list a)) a))
(defun bdt-let-fix (x) (let ((a x)) (declare (type fixnum a)) a))
(defun bdt-let-range (x) (let ((a x)) (declare (type (integer 0 10) a)) a))
(defun bdt-let-str (x) (let ((a x)) (declare (type simple-string a)) a))
(defun bdt-let* (x) (let* ((b 1) (a x)) (declare (type fixnum a b)) (list a b)))
(defun bdt-mvb (x) (multiple-value-bind (a b) (values x 2) (declare (type fixnum a) (ignorable b)) a))
(defun bdt-dbind (x) (destructuring-bind (a b) x (declare (type fixnum a) (ignorable b)) a))
(defun bdt-aux (x &aux (a x)) (declare (type fixnum a)) a)
(defun bdt-safety0 (x) (declare (optimize (safety 0))) (let ((a x)) (declare (type list a)) (consp a)))
(defun bdt-nil-init () (let ((a nil) (n 0)) (declare (type fixnum a n)) (list a n)))

(defmacro bdt-err (form)
  `(handler-case ,form (type-error (c) (list :type-error (type-error-datum c)))))

(deftest-emitting-only binding-declared-type-check.violations-signal
  (list (bdt-err (bdt-let 5)) (bdt-err (bdt-let-fix "x")) (bdt-err (bdt-let-fix 1.5))
        (bdt-err (bdt-let-range 11)) (bdt-err (bdt-let-range -1)) (bdt-err (bdt-let-str 5))
        (bdt-err (bdt-let* "x")) (bdt-err (bdt-mvb "x")) (bdt-err (bdt-dbind '("x" 1)))
        (bdt-err (bdt-aux "x")))
  ((:type-error 5) (:type-error "x") (:type-error 1.5) (:type-error 11) (:type-error -1)
   (:type-error 5) (:type-error "x") (:type-error "x") (:type-error "x") (:type-error "x")))

(deftest-emitting-only binding-declared-type-check.valid-values-pass
  (list (bdt-let nil) (bdt-let '(1 2)) (bdt-let-fix 0) (bdt-let-fix most-positive-fixnum)
        (bdt-let-range 0) (bdt-let-range 10) (bdt-let-str "abc") (bdt-let-str "")
        (bdt-let* 5) (bdt-mvb 7) (bdt-dbind '(3 4)) (bdt-aux 9) (bdt-nil-init))
  (nil (1 2) 0 #.most-positive-fixnum 0 10 "abc" "" (5 1) 7 3 9 (nil 0)))

(deftest-emitting-only binding-declared-type-check.nil-and-zero-literals-and-missing-parts-pass
  (list (multiple-value-bind (a b) (values) (declare (type (or null fixnum) a b)) (list a b))
        (destructuring-bind (a &optional b) '(1) (declare (type (or null fixnum) b)) (list a b))
        (destructuring-bind (&optional (a 3)) nil (declare (type fixnum a)) a)
        (funcall (lambda (&optional (a 5)) (declare (type fixnum a)) a)))
  ((nil nil) (1 nil) 3 5))

(deftest-emitting-only binding-declared-type-check.safety-0-trusts-the-declaration
  (bdt-safety0 '(1))
  t)
