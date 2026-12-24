;;; An &ENVIRONMENT macro that asks about a variable's declarations, in a place whose scope is not the
;;; one around it: an initializer of a lambda list, a later init of a LET*, the body of a DEFUN inside a
;;; binding form. When its expansion assigns an outer variable, the assignment must be seen outside.

(defmacro %emi-typed (x then else &environment env)
  (if (assoc 'type (nth-value 2 (dotcl-cltl2:variable-information x env))) then else))

(defmacro %emi-special (x then else &environment env)
  (if (eq :special (dotcl-cltl2:variable-information x env)) then else))

(defmacro %emi-symbol-macro (x then else &environment env)
  (if (eq :symbol-macro (dotcl-cltl2:variable-information x env)) then else))

;;; Each function returns the value the initializer gave (5 when it assigned) and the outer variable.
;;; Without the emitter the macro is told nothing of a type or SPECIAL: tests that need the answer are emitting-only.

(defun %emi-optional ()
  (let ((z 0))
    (let ((g (lambda (x &optional (y (%emi-typed x (setq z 5) 0))) (declare (type fixnum x)) (list x y))))
      (list (funcall g 2) z))))
(deftest-emitting-only env-macro-analysis-initializers.optional (%emi-optional) ((2 5) 5))

(defun %emi-outer-declared ()
  (let ((z 0) (x 1))
    (declare (type fixnum x))
    (let ((g (lambda (&optional (x 2.0) (y (%emi-typed x 0 (setq z 5)))) (list x y))))
      (list (funcall g) z x))))
(deftest env-macro-analysis-initializers.outer-variable-declared (%emi-outer-declared) ((2.0 5) 5 1))

(defun %emi-key ()
  (let ((z 0))
    (let ((g (lambda (&key (x 1) (y (%emi-typed x (setq z 5) 0))) (declare (type fixnum x)) (list x y))))
      (list (funcall g :x 3) z))))
(deftest-emitting-only env-macro-analysis-initializers.key (%emi-key) ((3 5) 5))

;;; Whether an &AUX init sees the declaration is not what is tested here: the value and the variable agree.
(defun %emi-aux ()
  (let ((z 0))
    (let ((g (lambda (x &aux (y (%emi-typed x (setq z 5) 0))) (declare (type fixnum x)) (list x y))))
      (let ((r (funcall g 2))) (list (first r) (eql (second r) z))))))
(deftest env-macro-analysis-initializers.aux (%emi-aux) (2 t))

(defun %emi-flet-aux ()
  (let ((z 0) (x 1))
    (declare (type fixnum x))
    (flet ((g (x &aux (y (%emi-typed x 0 (setq z 5)))) (declare (type fixnum x)) (list x y)))
      (let ((r (g 2))) (list (first r) (eql (second r) z) x)))))
(deftest env-macro-analysis-initializers.flet-aux (%emi-flet-aux) (2 t 1))

(defun %emi-labels-aux ()
  (let ((z 0))
    (labels ((g (x &aux (y (%emi-typed x 0 (setq z 5)))) (declare (type fixnum x)) (list x y)))
      (let ((r (g 2))) (list (first r) (eql (second r) z))))))
(deftest env-macro-analysis-initializers.labels-aux (%emi-labels-aux) (2 t))

(defun %emi-supplied-p ()
  (let ((z 0))
    (let ((g (lambda (&optional (x 1 xp) (y (%emi-typed xp (setq z 5) 0) yp))
               (declare (type (member t nil) xp))
               (list x xp y yp))))
      (list (funcall g) z))))
(deftest-emitting-only env-macro-analysis-initializers.supplied-p (%emi-supplied-p) ((1 nil 5 nil) 5))

(defun %emi-key-supplied-p ()
  (let ((z 0) (xp 1))
    (declare (fixnum xp))
    (let ((g (lambda (&key ((:k x) 1 xp) (y (%emi-typed xp 0 (setq z 5)))) (list x xp y))))
      (list (funcall g :k 3) z xp))))
(deftest env-macro-analysis-initializers.key-supplied-p (%emi-key-supplied-p) ((3 t 5) 5 1))

(defun %emi-symbol-macro-hidden ()
  (let ((z 0))
    (symbol-macrolet ((x 1))
      (let ((g (lambda (x &aux (y (%emi-symbol-macro x 0 (setq z 5)))) (list x y))))
        (list (funcall g 3) z)))))
(deftest env-macro-analysis-initializers.symbol-macro-hidden (%emi-symbol-macro-hidden) ((3 5) 5))

(defun %emi-special-parameter ()
  (let ((z 0))
    (let ((g (lambda (x &optional (y (%emi-special x (setq z 5) 0))) (declare (special x)) (list x y))))
      (list (funcall g 3) z))))
(deftest-emitting-only env-macro-analysis-initializers.special-parameter (%emi-special-parameter) ((3 5) 5))

(defun %emi-special-hidden ()
  (let ((z 0) (x 1))
    (declare (special x))
    (let ((g (lambda (x &optional (y (%emi-special x 0 (setq z 5)))) (list x y))))
      (list (funcall g 3) z))))
(deftest env-macro-analysis-initializers.special-hidden (%emi-special-hidden) ((3 5) 5))

(defun %emi-read ()
  (let ((z 0))
    (let ((g (lambda (x &optional (y (%emi-typed x z 0))) (declare (type fixnum x)) (list x y))))
      (setq z 9)
      (list (funcall g 2) z))))
(deftest-emitting-only env-macro-analysis-initializers.reads-the-outer-variable (%emi-read) ((2 9) 9))

(defun %emi-nested ()
  (let ((z 0))
    (let ((g (lambda (x &optional (h (lambda (&optional (y (%emi-typed x (setq z 5) 0))) y)))
               (declare (type fixnum x))
               (list x (funcall h)))))
      (list (funcall g 2) z))))
(deftest-emitting-only env-macro-analysis-initializers.nested (%emi-nested) ((2 5) 5))

(defun %emi-flet-in-initializer ()
  (let ((z 0))
    (let ((g (lambda (x &optional (h (flet ((q () (%emi-typed x (setq z 5) 0))) (q))))
               (declare (type fixnum x))
               (list x h))))
      (list (funcall g 2) z))))
(deftest-emitting-only env-macro-analysis-initializers.flet-in-the-initializer (%emi-flet-in-initializer) ((2 5) 5))

(defun %emi-applied ()
  (let ((z 0))
    (let ((f (lambda () z)))
      (list ((lambda (x &optional (y (%emi-typed x (setq z 5) 0))) (declare (type fixnum x)) (list x y)) 2)
            (funcall f) z))))
(deftest-emitting-only env-macro-analysis-initializers.applied-lambda (%emi-applied) ((2 5) 5 5))

;;; A later init of a LET*: whichever way the macro is answered, the value and the variable agree.
(defun %emi-let* ()
  (let ((z 0))
    (let ((g (lambda ()
               (let* ((x 2) (y (%emi-typed x (setq z 5) 0)))
                 (declare (type fixnum x))
                 (list x y)))))
      (let ((r (funcall g))) (list (first r) (eql (second r) z))))))
(deftest env-macro-analysis-initializers.let* (%emi-let*) (2 t))

(defun %emi-defun-body ()
  (let ((z 0) (x 1))
    (declare (type fixnum x))
    (defun %emi-inner-1 (x) (%emi-typed x 0 (setq z 5)) x)
    (list (%emi-inner-1 2.0) z x)))
(deftest env-macro-analysis-initializers.defun-body (%emi-defun-body) (2.0 5 1))

(defun %emi-defun-body-declared ()
  (let ((z 0))
    (defun %emi-inner-2 (x) (declare (type fixnum x)) (%emi-typed x (setq z 5) 0) x)
    (list (%emi-inner-2 2) z)))
(deftest-emitting-only env-macro-analysis-initializers.defun-body-declared (%emi-defun-body-declared) (2 5))
