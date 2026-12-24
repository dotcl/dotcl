;;; Environment macros (&ENVIRONMENT, asking the CLtL2 environment about declarations) inside the
;;; scope of variables that are assigned and captured: the analysis that decides which variables
;;; need a cell looks through the macro's expansion, made with the declaration frames the code
;;; generator will have; the answers must be those of the code generator in every kind of scope.

(defmacro %ema-ask (form &environment env)
  (dotcl-cltl2:variable-information 'zzz-not-a-variable env)
  form)

(defmacro %ema-inc (v &environment env)
  (dotcl-cltl2:variable-information v env)
  `(setq ,v (1+ ,v)))

(defmacro %ema-get (v &environment env)
  (dotcl-cltl2:variable-information v env)
  v)

(defmacro %ema-ty (v &environment env)
  (let ((decls (nth-value 2 (dotcl-cltl2:variable-information v env))))
    (if (assoc 'type decls) :typed :untyped)))


(defun %ema-c1-decl-plain ()
  (let ((x 0) (g nil)) (declare (fixnum x)) (setq g (lambda () (%ema-inc x))) (funcall g) (funcall g) (%ema-get x)))
(deftest ema.c1-decl-plain (%ema-c1-decl-plain) 2)

(defun %ema-c1-decl-let ()
  (let ((pad 1)) (declare (ignorable pad)) (let ((x 0) (g nil)) (declare (fixnum x)) (setq g (lambda () (%ema-inc x))) (funcall g) (funcall g) (%ema-get x))))
(deftest ema.c1-decl-let (%ema-c1-decl-let) 2)

(defun %ema-c1-decl-letstar ()
  (let* ((pad 1) (pad2 pad)) (declare (ignorable pad pad2)) (let ((x 0) (g nil)) (declare (fixnum x)) (setq g (lambda () (%ema-inc x))) (funcall g) (funcall g) (%ema-get x))))
(deftest ema.c1-decl-letstar (%ema-c1-decl-letstar) 2)

(defun %ema-c1-decl-lambda ()
  (funcall (lambda () (let ((x 0) (g nil)) (declare (fixnum x)) (setq g (lambda () (%ema-inc x))) (funcall g) (funcall g) (%ema-get x)))))
(deftest ema.c1-decl-lambda (%ema-c1-decl-lambda) 2)

(defun %ema-c1-decl-flet ()
  (flet ((helper () 1)) (declare (ignorable #'helper)) (let ((x 0) (g nil)) (declare (fixnum x)) (setq g (lambda () (%ema-inc x))) (funcall g) (funcall g) (%ema-get x))))
(deftest ema.c1-decl-flet (%ema-c1-decl-flet) 2)

(defun %ema-c1-decl-labels ()
  (labels ((helper (n) (if (> n 0) (helper (1- n)) 0))) (declare (ignorable #'helper)) (let ((x 0) (g nil)) (declare (fixnum x)) (setq g (lambda () (%ema-inc x))) (funcall g) (funcall g) (%ema-get x))))
(deftest ema.c1-decl-labels (%ema-c1-decl-labels) 2)

(defun %ema-c1-decl-locally ()
  (locally (declare (optimize (speed 1))) (let ((x 0) (g nil)) (declare (fixnum x)) (setq g (lambda () (%ema-inc x))) (funcall g) (funcall g) (%ema-get x))))
(deftest ema.c1-decl-locally (%ema-c1-decl-locally) 2)

(defun %ema-c1-decl-block ()
  (block outer (let ((x 0) (g nil)) (declare (fixnum x)) (setq g (lambda () (%ema-inc x))) (funcall g) (funcall g) (%ema-get x))))
(deftest ema.c1-decl-block (%ema-c1-decl-block) 2)

(defun %ema-c1-decl-handler-case ()
  (handler-case (let ((x 0) (g nil)) (declare (fixnum x)) (setq g (lambda () (%ema-inc x))) (funcall g) (funcall g) (%ema-get x)) (error () :error)))
(deftest ema.c1-decl-handler-case (%ema-c1-decl-handler-case) 2)

(defun %ema-c1-decl-mvb ()
  (multiple-value-bind (a b) (values 1 2) (declare (ignorable a b)) (let ((x 0) (g nil)) (declare (fixnum x)) (setq g (lambda () (%ema-inc x))) (funcall g) (funcall g) (%ema-get x))))
(deftest ema.c1-decl-mvb (%ema-c1-decl-mvb) 2)

(defun %ema-c1-decl-dolist ()
  (let ((r nil)) (dolist (i '(1)) (declare (ignorable i)) (setq r (let ((x 0) (g nil)) (declare (fixnum x)) (setq g (lambda () (%ema-inc x))) (funcall g) (funcall g) (%ema-get x)))) r))
(deftest ema.c1-decl-dolist (%ema-c1-decl-dolist) 2)

(defun %ema-c1-decl-macrolet ()
  (macrolet ((same (f) f)) (same (let ((x 0) (g nil)) (declare (fixnum x)) (setq g (lambda () (%ema-inc x))) (funcall g) (funcall g) (%ema-get x)))))
(deftest ema.c1-decl-macrolet (%ema-c1-decl-macrolet) 2)

(defun %ema-c1-decl-symbol-macrolet ()
  (symbol-macrolet ((sm 42)) (progn sm (let ((x 0) (g nil)) (declare (fixnum x)) (setq g (lambda () (%ema-inc x))) (funcall g) (funcall g) (%ema-get x)))))
(deftest ema.c1-decl-symbol-macrolet (%ema-c1-decl-symbol-macrolet) 2)

(defun %ema-c1-decl-unwind-protect ()
  (unwind-protect (let ((x 0) (g nil)) (declare (fixnum x)) (setq g (lambda () (%ema-inc x))) (funcall g) (funcall g) (%ema-get x)) nil))
(deftest ema.c1-decl-unwind-protect (%ema-c1-decl-unwind-protect) 2)

(defun %ema-c1-decl-progn ()
  (progn 1 (let ((x 0) (g nil)) (declare (fixnum x)) (setq g (lambda () (%ema-inc x))) (funcall g) (funcall g) (%ema-get x))))
(deftest ema.c1-decl-progn (%ema-c1-decl-progn) 2)

(defun %ema-c1-nodecl-plain ()
  (let ((x 0) (g nil))  (setq g (lambda () (%ema-inc x))) (funcall g) (funcall g) (%ema-get x)))
(deftest ema.c1-nodecl-plain (%ema-c1-nodecl-plain) 2)

(defun %ema-c1-nodecl-let ()
  (let ((pad 1)) (declare (ignorable pad)) (let ((x 0) (g nil))  (setq g (lambda () (%ema-inc x))) (funcall g) (funcall g) (%ema-get x))))
(deftest ema.c1-nodecl-let (%ema-c1-nodecl-let) 2)

(defun %ema-c1-nodecl-letstar ()
  (let* ((pad 1) (pad2 pad)) (declare (ignorable pad pad2)) (let ((x 0) (g nil))  (setq g (lambda () (%ema-inc x))) (funcall g) (funcall g) (%ema-get x))))
(deftest ema.c1-nodecl-letstar (%ema-c1-nodecl-letstar) 2)

(defun %ema-c1-nodecl-lambda ()
  (funcall (lambda () (let ((x 0) (g nil))  (setq g (lambda () (%ema-inc x))) (funcall g) (funcall g) (%ema-get x)))))
(deftest ema.c1-nodecl-lambda (%ema-c1-nodecl-lambda) 2)

(defun %ema-c1-nodecl-flet ()
  (flet ((helper () 1)) (declare (ignorable #'helper)) (let ((x 0) (g nil))  (setq g (lambda () (%ema-inc x))) (funcall g) (funcall g) (%ema-get x))))
(deftest ema.c1-nodecl-flet (%ema-c1-nodecl-flet) 2)

(defun %ema-c1-nodecl-labels ()
  (labels ((helper (n) (if (> n 0) (helper (1- n)) 0))) (declare (ignorable #'helper)) (let ((x 0) (g nil))  (setq g (lambda () (%ema-inc x))) (funcall g) (funcall g) (%ema-get x))))
(deftest ema.c1-nodecl-labels (%ema-c1-nodecl-labels) 2)

(defun %ema-c1-nodecl-locally ()
  (locally (declare (optimize (speed 1))) (let ((x 0) (g nil))  (setq g (lambda () (%ema-inc x))) (funcall g) (funcall g) (%ema-get x))))
(deftest ema.c1-nodecl-locally (%ema-c1-nodecl-locally) 2)

(defun %ema-c1-nodecl-block ()
  (block outer (let ((x 0) (g nil))  (setq g (lambda () (%ema-inc x))) (funcall g) (funcall g) (%ema-get x))))
(deftest ema.c1-nodecl-block (%ema-c1-nodecl-block) 2)

(defun %ema-c1-nodecl-handler-case ()
  (handler-case (let ((x 0) (g nil))  (setq g (lambda () (%ema-inc x))) (funcall g) (funcall g) (%ema-get x)) (error () :error)))
(deftest ema.c1-nodecl-handler-case (%ema-c1-nodecl-handler-case) 2)

(defun %ema-c1-nodecl-mvb ()
  (multiple-value-bind (a b) (values 1 2) (declare (ignorable a b)) (let ((x 0) (g nil))  (setq g (lambda () (%ema-inc x))) (funcall g) (funcall g) (%ema-get x))))
(deftest ema.c1-nodecl-mvb (%ema-c1-nodecl-mvb) 2)

(defun %ema-c1-nodecl-dolist ()
  (let ((r nil)) (dolist (i '(1)) (declare (ignorable i)) (setq r (let ((x 0) (g nil))  (setq g (lambda () (%ema-inc x))) (funcall g) (funcall g) (%ema-get x)))) r))
(deftest ema.c1-nodecl-dolist (%ema-c1-nodecl-dolist) 2)

(defun %ema-c1-nodecl-macrolet ()
  (macrolet ((same (f) f)) (same (let ((x 0) (g nil))  (setq g (lambda () (%ema-inc x))) (funcall g) (funcall g) (%ema-get x)))))
(deftest ema.c1-nodecl-macrolet (%ema-c1-nodecl-macrolet) 2)

(defun %ema-c1-nodecl-symbol-macrolet ()
  (symbol-macrolet ((sm 42)) (progn sm (let ((x 0) (g nil))  (setq g (lambda () (%ema-inc x))) (funcall g) (funcall g) (%ema-get x)))))
(deftest ema.c1-nodecl-symbol-macrolet (%ema-c1-nodecl-symbol-macrolet) 2)

(defun %ema-c1-nodecl-unwind-protect ()
  (unwind-protect (let ((x 0) (g nil))  (setq g (lambda () (%ema-inc x))) (funcall g) (funcall g) (%ema-get x)) nil))
(deftest ema.c1-nodecl-unwind-protect (%ema-c1-nodecl-unwind-protect) 2)

(defun %ema-c1-nodecl-progn ()
  (progn 1 (let ((x 0) (g nil))  (setq g (lambda () (%ema-inc x))) (funcall g) (funcall g) (%ema-get x))))
(deftest ema.c1-nodecl-progn (%ema-c1-nodecl-progn) 2)

(defun %ema-c2-decl-plain ()
  (let ((x 0) (g nil)) (declare (fixnum x)) (setq g (lambda () x)) (%ema-inc x) (funcall g)))
(deftest ema.c2-decl-plain (%ema-c2-decl-plain) 1)

(defun %ema-c2-decl-let ()
  (let ((pad 1)) (declare (ignorable pad)) (let ((x 0) (g nil)) (declare (fixnum x)) (setq g (lambda () x)) (%ema-inc x) (funcall g))))
(deftest ema.c2-decl-let (%ema-c2-decl-let) 1)

(defun %ema-c2-decl-letstar ()
  (let* ((pad 1) (pad2 pad)) (declare (ignorable pad pad2)) (let ((x 0) (g nil)) (declare (fixnum x)) (setq g (lambda () x)) (%ema-inc x) (funcall g))))
(deftest ema.c2-decl-letstar (%ema-c2-decl-letstar) 1)

(defun %ema-c2-decl-lambda ()
  (funcall (lambda () (let ((x 0) (g nil)) (declare (fixnum x)) (setq g (lambda () x)) (%ema-inc x) (funcall g)))))
(deftest ema.c2-decl-lambda (%ema-c2-decl-lambda) 1)

(defun %ema-c2-decl-flet ()
  (flet ((helper () 1)) (declare (ignorable #'helper)) (let ((x 0) (g nil)) (declare (fixnum x)) (setq g (lambda () x)) (%ema-inc x) (funcall g))))
(deftest ema.c2-decl-flet (%ema-c2-decl-flet) 1)

(defun %ema-c2-decl-labels ()
  (labels ((helper (n) (if (> n 0) (helper (1- n)) 0))) (declare (ignorable #'helper)) (let ((x 0) (g nil)) (declare (fixnum x)) (setq g (lambda () x)) (%ema-inc x) (funcall g))))
(deftest ema.c2-decl-labels (%ema-c2-decl-labels) 1)

(defun %ema-c2-decl-locally ()
  (locally (declare (optimize (speed 1))) (let ((x 0) (g nil)) (declare (fixnum x)) (setq g (lambda () x)) (%ema-inc x) (funcall g))))
(deftest ema.c2-decl-locally (%ema-c2-decl-locally) 1)

(defun %ema-c2-decl-block ()
  (block outer (let ((x 0) (g nil)) (declare (fixnum x)) (setq g (lambda () x)) (%ema-inc x) (funcall g))))
(deftest ema.c2-decl-block (%ema-c2-decl-block) 1)

(defun %ema-c2-decl-handler-case ()
  (handler-case (let ((x 0) (g nil)) (declare (fixnum x)) (setq g (lambda () x)) (%ema-inc x) (funcall g)) (error () :error)))
(deftest ema.c2-decl-handler-case (%ema-c2-decl-handler-case) 1)

(defun %ema-c2-decl-mvb ()
  (multiple-value-bind (a b) (values 1 2) (declare (ignorable a b)) (let ((x 0) (g nil)) (declare (fixnum x)) (setq g (lambda () x)) (%ema-inc x) (funcall g))))
(deftest ema.c2-decl-mvb (%ema-c2-decl-mvb) 1)

(defun %ema-c2-decl-dolist ()
  (let ((r nil)) (dolist (i '(1)) (declare (ignorable i)) (setq r (let ((x 0) (g nil)) (declare (fixnum x)) (setq g (lambda () x)) (%ema-inc x) (funcall g)))) r))
(deftest ema.c2-decl-dolist (%ema-c2-decl-dolist) 1)

(defun %ema-c2-decl-macrolet ()
  (macrolet ((same (f) f)) (same (let ((x 0) (g nil)) (declare (fixnum x)) (setq g (lambda () x)) (%ema-inc x) (funcall g)))))
(deftest ema.c2-decl-macrolet (%ema-c2-decl-macrolet) 1)

(defun %ema-c2-decl-symbol-macrolet ()
  (symbol-macrolet ((sm 42)) (progn sm (let ((x 0) (g nil)) (declare (fixnum x)) (setq g (lambda () x)) (%ema-inc x) (funcall g)))))
(deftest ema.c2-decl-symbol-macrolet (%ema-c2-decl-symbol-macrolet) 1)

(defun %ema-c2-decl-unwind-protect ()
  (unwind-protect (let ((x 0) (g nil)) (declare (fixnum x)) (setq g (lambda () x)) (%ema-inc x) (funcall g)) nil))
(deftest ema.c2-decl-unwind-protect (%ema-c2-decl-unwind-protect) 1)

(defun %ema-c2-decl-progn ()
  (progn 1 (let ((x 0) (g nil)) (declare (fixnum x)) (setq g (lambda () x)) (%ema-inc x) (funcall g))))
(deftest ema.c2-decl-progn (%ema-c2-decl-progn) 1)

(defun %ema-c2-nodecl-plain ()
  (let ((x 0) (g nil))  (setq g (lambda () x)) (%ema-inc x) (funcall g)))
(deftest ema.c2-nodecl-plain (%ema-c2-nodecl-plain) 1)

(defun %ema-c2-nodecl-let ()
  (let ((pad 1)) (declare (ignorable pad)) (let ((x 0) (g nil))  (setq g (lambda () x)) (%ema-inc x) (funcall g))))
(deftest ema.c2-nodecl-let (%ema-c2-nodecl-let) 1)

(defun %ema-c2-nodecl-letstar ()
  (let* ((pad 1) (pad2 pad)) (declare (ignorable pad pad2)) (let ((x 0) (g nil))  (setq g (lambda () x)) (%ema-inc x) (funcall g))))
(deftest ema.c2-nodecl-letstar (%ema-c2-nodecl-letstar) 1)

(defun %ema-c2-nodecl-lambda ()
  (funcall (lambda () (let ((x 0) (g nil))  (setq g (lambda () x)) (%ema-inc x) (funcall g)))))
(deftest ema.c2-nodecl-lambda (%ema-c2-nodecl-lambda) 1)

(defun %ema-c2-nodecl-flet ()
  (flet ((helper () 1)) (declare (ignorable #'helper)) (let ((x 0) (g nil))  (setq g (lambda () x)) (%ema-inc x) (funcall g))))
(deftest ema.c2-nodecl-flet (%ema-c2-nodecl-flet) 1)

(defun %ema-c2-nodecl-labels ()
  (labels ((helper (n) (if (> n 0) (helper (1- n)) 0))) (declare (ignorable #'helper)) (let ((x 0) (g nil))  (setq g (lambda () x)) (%ema-inc x) (funcall g))))
(deftest ema.c2-nodecl-labels (%ema-c2-nodecl-labels) 1)

(defun %ema-c2-nodecl-locally ()
  (locally (declare (optimize (speed 1))) (let ((x 0) (g nil))  (setq g (lambda () x)) (%ema-inc x) (funcall g))))
(deftest ema.c2-nodecl-locally (%ema-c2-nodecl-locally) 1)

(defun %ema-c2-nodecl-block ()
  (block outer (let ((x 0) (g nil))  (setq g (lambda () x)) (%ema-inc x) (funcall g))))
(deftest ema.c2-nodecl-block (%ema-c2-nodecl-block) 1)

(defun %ema-c2-nodecl-handler-case ()
  (handler-case (let ((x 0) (g nil))  (setq g (lambda () x)) (%ema-inc x) (funcall g)) (error () :error)))
(deftest ema.c2-nodecl-handler-case (%ema-c2-nodecl-handler-case) 1)

(defun %ema-c2-nodecl-mvb ()
  (multiple-value-bind (a b) (values 1 2) (declare (ignorable a b)) (let ((x 0) (g nil))  (setq g (lambda () x)) (%ema-inc x) (funcall g))))
(deftest ema.c2-nodecl-mvb (%ema-c2-nodecl-mvb) 1)

(defun %ema-c2-nodecl-dolist ()
  (let ((r nil)) (dolist (i '(1)) (declare (ignorable i)) (setq r (let ((x 0) (g nil))  (setq g (lambda () x)) (%ema-inc x) (funcall g)))) r))
(deftest ema.c2-nodecl-dolist (%ema-c2-nodecl-dolist) 1)

(defun %ema-c2-nodecl-macrolet ()
  (macrolet ((same (f) f)) (same (let ((x 0) (g nil))  (setq g (lambda () x)) (%ema-inc x) (funcall g)))))
(deftest ema.c2-nodecl-macrolet (%ema-c2-nodecl-macrolet) 1)

(defun %ema-c2-nodecl-symbol-macrolet ()
  (symbol-macrolet ((sm 42)) (progn sm (let ((x 0) (g nil))  (setq g (lambda () x)) (%ema-inc x) (funcall g)))))
(deftest ema.c2-nodecl-symbol-macrolet (%ema-c2-nodecl-symbol-macrolet) 1)

(defun %ema-c2-nodecl-unwind-protect ()
  (unwind-protect (let ((x 0) (g nil))  (setq g (lambda () x)) (%ema-inc x) (funcall g)) nil))
(deftest ema.c2-nodecl-unwind-protect (%ema-c2-nodecl-unwind-protect) 1)

(defun %ema-c2-nodecl-progn ()
  (progn 1 (let ((x 0) (g nil))  (setq g (lambda () x)) (%ema-inc x) (funcall g))))
(deftest ema.c2-nodecl-progn (%ema-c2-nodecl-progn) 1)

(defun %ema-c3-decl-plain ()
  (let ((x 5)) (declare (fixnum x)) (list (%ema-ty x) (funcall (lambda () x)))))
(deftest-compiled-only ema.c3-decl-plain (%ema-c3-decl-plain) (:typed 5))

(defun %ema-c3-decl-let ()
  (let ((pad 1)) (declare (ignorable pad)) (let ((x 5)) (declare (fixnum x)) (list (%ema-ty x) (funcall (lambda () x))))))
(deftest-compiled-only ema.c3-decl-let (%ema-c3-decl-let) (:typed 5))

(defun %ema-c3-decl-letstar ()
  (let* ((pad 1) (pad2 pad)) (declare (ignorable pad pad2)) (let ((x 5)) (declare (fixnum x)) (list (%ema-ty x) (funcall (lambda () x))))))
(deftest-compiled-only ema.c3-decl-letstar (%ema-c3-decl-letstar) (:typed 5))

(defun %ema-c3-decl-lambda ()
  (funcall (lambda () (let ((x 5)) (declare (fixnum x)) (list (%ema-ty x) (funcall (lambda () x)))))))
(deftest-compiled-only ema.c3-decl-lambda (%ema-c3-decl-lambda) (:typed 5))

(defun %ema-c3-decl-flet ()
  (flet ((helper () 1)) (declare (ignorable #'helper)) (let ((x 5)) (declare (fixnum x)) (list (%ema-ty x) (funcall (lambda () x))))))
(deftest-compiled-only ema.c3-decl-flet (%ema-c3-decl-flet) (:typed 5))

(defun %ema-c3-decl-labels ()
  (labels ((helper (n) (if (> n 0) (helper (1- n)) 0))) (declare (ignorable #'helper)) (let ((x 5)) (declare (fixnum x)) (list (%ema-ty x) (funcall (lambda () x))))))
(deftest-compiled-only ema.c3-decl-labels (%ema-c3-decl-labels) (:typed 5))

(defun %ema-c3-decl-locally ()
  (locally (declare (optimize (speed 1))) (let ((x 5)) (declare (fixnum x)) (list (%ema-ty x) (funcall (lambda () x))))))
(deftest-compiled-only ema.c3-decl-locally (%ema-c3-decl-locally) (:typed 5))

(defun %ema-c3-decl-block ()
  (block outer (let ((x 5)) (declare (fixnum x)) (list (%ema-ty x) (funcall (lambda () x))))))
(deftest-compiled-only ema.c3-decl-block (%ema-c3-decl-block) (:typed 5))

(defun %ema-c3-decl-handler-case ()
  (handler-case (let ((x 5)) (declare (fixnum x)) (list (%ema-ty x) (funcall (lambda () x)))) (error () :error)))
(deftest-compiled-only ema.c3-decl-handler-case (%ema-c3-decl-handler-case) (:typed 5))

(defun %ema-c3-decl-mvb ()
  (multiple-value-bind (a b) (values 1 2) (declare (ignorable a b)) (let ((x 5)) (declare (fixnum x)) (list (%ema-ty x) (funcall (lambda () x))))))
(deftest-compiled-only ema.c3-decl-mvb (%ema-c3-decl-mvb) (:typed 5))

(defun %ema-c3-decl-dolist ()
  (let ((r nil)) (dolist (i '(1)) (declare (ignorable i)) (setq r (let ((x 5)) (declare (fixnum x)) (list (%ema-ty x) (funcall (lambda () x)))))) r))
(deftest-compiled-only ema.c3-decl-dolist (%ema-c3-decl-dolist) (:typed 5))

(defun %ema-c3-decl-macrolet ()
  (macrolet ((same (f) f)) (same (let ((x 5)) (declare (fixnum x)) (list (%ema-ty x) (funcall (lambda () x)))))))
(deftest-compiled-only ema.c3-decl-macrolet (%ema-c3-decl-macrolet) (:typed 5))

(defun %ema-c3-decl-symbol-macrolet ()
  (symbol-macrolet ((sm 42)) (progn sm (let ((x 5)) (declare (fixnum x)) (list (%ema-ty x) (funcall (lambda () x)))))))
(deftest-compiled-only ema.c3-decl-symbol-macrolet (%ema-c3-decl-symbol-macrolet) (:typed 5))

(defun %ema-c3-decl-unwind-protect ()
  (unwind-protect (let ((x 5)) (declare (fixnum x)) (list (%ema-ty x) (funcall (lambda () x)))) nil))
(deftest-compiled-only ema.c3-decl-unwind-protect (%ema-c3-decl-unwind-protect) (:typed 5))

(defun %ema-c3-decl-progn ()
  (progn 1 (let ((x 5)) (declare (fixnum x)) (list (%ema-ty x) (funcall (lambda () x))))))
(deftest-compiled-only ema.c3-decl-progn (%ema-c3-decl-progn) (:typed 5))

(defun %ema-c3-nodecl-plain ()
  (let ((x 5))  (list (%ema-ty x) (funcall (lambda () x)))))
(deftest ema.c3-nodecl-plain (%ema-c3-nodecl-plain) (:untyped 5))

(defun %ema-c3-nodecl-let ()
  (let ((pad 1)) (declare (ignorable pad)) (let ((x 5))  (list (%ema-ty x) (funcall (lambda () x))))))
(deftest ema.c3-nodecl-let (%ema-c3-nodecl-let) (:untyped 5))

(defun %ema-c3-nodecl-letstar ()
  (let* ((pad 1) (pad2 pad)) (declare (ignorable pad pad2)) (let ((x 5))  (list (%ema-ty x) (funcall (lambda () x))))))
(deftest ema.c3-nodecl-letstar (%ema-c3-nodecl-letstar) (:untyped 5))

(defun %ema-c3-nodecl-lambda ()
  (funcall (lambda () (let ((x 5))  (list (%ema-ty x) (funcall (lambda () x)))))))
(deftest ema.c3-nodecl-lambda (%ema-c3-nodecl-lambda) (:untyped 5))

(defun %ema-c3-nodecl-flet ()
  (flet ((helper () 1)) (declare (ignorable #'helper)) (let ((x 5))  (list (%ema-ty x) (funcall (lambda () x))))))
(deftest ema.c3-nodecl-flet (%ema-c3-nodecl-flet) (:untyped 5))

(defun %ema-c3-nodecl-labels ()
  (labels ((helper (n) (if (> n 0) (helper (1- n)) 0))) (declare (ignorable #'helper)) (let ((x 5))  (list (%ema-ty x) (funcall (lambda () x))))))
(deftest ema.c3-nodecl-labels (%ema-c3-nodecl-labels) (:untyped 5))

(defun %ema-c3-nodecl-locally ()
  (locally (declare (optimize (speed 1))) (let ((x 5))  (list (%ema-ty x) (funcall (lambda () x))))))
(deftest ema.c3-nodecl-locally (%ema-c3-nodecl-locally) (:untyped 5))

(defun %ema-c3-nodecl-block ()
  (block outer (let ((x 5))  (list (%ema-ty x) (funcall (lambda () x))))))
(deftest ema.c3-nodecl-block (%ema-c3-nodecl-block) (:untyped 5))

(defun %ema-c3-nodecl-handler-case ()
  (handler-case (let ((x 5))  (list (%ema-ty x) (funcall (lambda () x)))) (error () :error)))
(deftest ema.c3-nodecl-handler-case (%ema-c3-nodecl-handler-case) (:untyped 5))

(defun %ema-c3-nodecl-mvb ()
  (multiple-value-bind (a b) (values 1 2) (declare (ignorable a b)) (let ((x 5))  (list (%ema-ty x) (funcall (lambda () x))))))
(deftest ema.c3-nodecl-mvb (%ema-c3-nodecl-mvb) (:untyped 5))

(defun %ema-c3-nodecl-dolist ()
  (let ((r nil)) (dolist (i '(1)) (declare (ignorable i)) (setq r (let ((x 5))  (list (%ema-ty x) (funcall (lambda () x)))))) r))
(deftest ema.c3-nodecl-dolist (%ema-c3-nodecl-dolist) (:untyped 5))

(defun %ema-c3-nodecl-macrolet ()
  (macrolet ((same (f) f)) (same (let ((x 5))  (list (%ema-ty x) (funcall (lambda () x)))))))
(deftest ema.c3-nodecl-macrolet (%ema-c3-nodecl-macrolet) (:untyped 5))

(defun %ema-c3-nodecl-symbol-macrolet ()
  (symbol-macrolet ((sm 42)) (progn sm (let ((x 5))  (list (%ema-ty x) (funcall (lambda () x)))))))
(deftest ema.c3-nodecl-symbol-macrolet (%ema-c3-nodecl-symbol-macrolet) (:untyped 5))

(defun %ema-c3-nodecl-unwind-protect ()
  (unwind-protect (let ((x 5))  (list (%ema-ty x) (funcall (lambda () x)))) nil))
(deftest ema.c3-nodecl-unwind-protect (%ema-c3-nodecl-unwind-protect) (:untyped 5))

(defun %ema-c3-nodecl-progn ()
  (progn 1 (let ((x 5))  (list (%ema-ty x) (funcall (lambda () x))))))
(deftest ema.c3-nodecl-progn (%ema-c3-nodecl-progn) (:untyped 5))

;;; A macro with side effects at expansion time may run more than once (the analysis expands it
;;; with the frames code generation will have, then code generation does); what the function
;;; computes must not depend on how often.

(defvar *%ema-count* 0)

(defmacro %ema-count-inc (v &environment env)
  (dotcl-cltl2:variable-information v env)
  (incf *%ema-count*)
  `(setq ,v (1+ ,v)))

(defun %ema-counter-fn ()
  (let ((x 0) (g nil))
    (setq g (lambda () (%ema-count-inc x)))
    (funcall g) (funcall g) (funcall g)
    x))
(deftest ema.side-effect-counter-result (%ema-counter-fn) 3)
(deftest ema.side-effect-counter-ran (and (>= *%ema-count* 1) (<= *%ema-count* 4)) t)

(defmacro %ema-gensym-let (v &environment env)
  (dotcl-cltl2:variable-information v env)
  (let ((tmp (gensym "TMP")))
    `(let ((,tmp (+ ,v 10))) (setq ,v ,tmp))))

(defun %ema-gensym-fn ()
  (let ((x 1) (g nil))
    (setq g (lambda () (%ema-gensym-let x)))
    (funcall g) (funcall g)
    x))
(deftest ema.side-effect-gensym-result (%ema-gensym-fn) 21)

(defmacro %ema-def-struct (name &environment env)
  (dotcl-cltl2:variable-information 'zz-not-a-variable env)
  `(defstruct ,name a b))

(%ema-def-struct %ema-point)
(deftest ema.side-effect-defstruct
  (let ((p (make-%ema-point :a 1 :b 2))) (list (%ema-point-a p) (%ema-point-b p)))
  (1 2))

(defvar *%ema-registry* nil)
(defmacro %ema-register (v &environment env)
  (dotcl-cltl2:variable-information v env)
  (pushnew v *%ema-registry*)
  v)
(defun %ema-register-fn () (let ((x 7)) (funcall (lambda () (%ema-register x)))))
(deftest ema.side-effect-registry-idempotent
  (list (%ema-register-fn) (length *%ema-registry*))
  (7 1))
