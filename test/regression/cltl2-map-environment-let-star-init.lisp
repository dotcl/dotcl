;;; MAP-ENVIRONMENT-VARIABLES in the init form of a LET* binding lists the variables
;;; the LET* bound before it, not only the frames around the LET*: a walker that asks
;;; the environment whether a name is lexical (hu.dwim.delico's WITH-CALL/CC) sees them.
;;; Compiled code only: the interpreter's environments carry no frames.

(defmacro lsi-vars (&environment env)
  (let ((out '()))
    (dotcl-cltl2:map-environment-variables
     (lambda (name kind decls expansion)
       (declare (ignore kind decls expansion))
       (push name out))
     env)
    `',(sort out #'string< :key #'symbol-name)))

(deftest-compiled-only cltl2-map-environment-let-star-init.earlier-bindings
  (let* ((a 1) (b (lsi-vars))) (list a b))
  (1 (a)))

(deftest-compiled-only cltl2-map-environment-let-star-init.with-outer-frame
  (let ((z 0))
    (let* ((a z) (b (lsi-vars)) (c (lsi-vars))) (list a b c)))
  (0 (a z) (a b z)))

(deftest-compiled-only cltl2-map-environment-let-star-init.parallel-let-unchanged
  (let ((z 0)) (let ((a z) (b (lsi-vars))) (list a b)))
  (0 (z)))

;;; A name the program wrote is listed whatever it looks like: a leading __, a lone __, an
;;; uninterned symbol (what a macro makes with GENSYM).
(defmacro lsi-names (&environment env)
  (let ((out '()))
    (dotcl-cltl2:map-environment-variables
     (lambda (name kind decls expansion)
       (declare (ignore kind decls expansion))
       (push (symbol-name name) out))
     env)
    `',(sort out #'string<)))

(deftest-compiled-only cltl2-map-environment-let-star-init.double-underscore-names
  (let* ((__foo 1) (__ 2) (b (lsi-names))) (list __foo __ b))
  (1 2 ("__" "__FOO")))

(deftest-compiled-only cltl2-map-environment-let-star-init.gensym-variable
  (let* ((#:u 1) (b (lsi-names))) b)
  ("U"))
