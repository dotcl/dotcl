;;; A literal argument that cannot have the type its function asks for ("Constant NIL conflicts with its asserted type REAL") is
;;; not reported in code a constant test leaves unreachable: (OR (NULL NIL) (< N NIL)), (IF T 1 (< N NIL)), (AND NIL ...), WHEN / UNLESS.
;;; parseq's REP expansion with an open bound is such a form, and the warning made ASDF fail the compile of its test system.
;;; The same literal in code that can run is still reported.

(defun %db-warnings (form)
  (let ((n 0))
    (handler-bind ((warning (lambda (w) (declare (ignorable w)) (incf n) (muffle-warning w))))
      (let ((*error-output* (make-broadcast-stream)))
        (compile nil form)))
    n))

(deftest-compiled-only dead-branch-warning.silent
  (mapcar #'%db-warnings
          '((lambda (n) (or (null nil) (< n nil)))
            (lambda (n) (or t (< n nil)))
            (lambda (n) (if (null nil) 1 (< n nil)))
            (lambda (n) (if nil (< n nil) 2))
            (lambda (n) (and nil (< n nil)))
            (lambda (n) (and (not t) (< n nil)))
            (lambda (n) (when nil (< n nil)))
            (lambda (n) (unless t (< n nil)))
            (lambda (n) (when (or (null nil) (< n nil)) (list n)))))
  (0 0 0 0 0 0 0 0 0))

(deftest-compiled-only dead-branch-warning.live-still-reported
  (mapcar (lambda (f) (if (plusp (%db-warnings f)) :warned :silent))
          '((lambda (n) (or (null n) (< n nil)))
            (lambda (n) (if (null n) 1 (< n nil)))
            (lambda (n) (and (null nil) (< n nil)))
            (lambda (n) (when t (< n nil)))
            (lambda (n) (or nil (< n nil)))
            (lambda (n) (< n nil))))
  (:warned :warned :warned :warned :warned :warned))

(deftest-compiled-only dead-branch-warning.values
  (list (funcall (compile nil '(lambda (n) (or (null nil) (< n nil)))) 3)
        (funcall (compile nil '(lambda (n) (if (null nil) :a (< n nil)))) 3)
        (funcall (compile nil '(lambda (n) (and nil (< n nil)))) 3))
  (t :a nil))
