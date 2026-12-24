;;; A DEFTYPE expander may define the predicate its expansion (SATISFIES P) names as a side effect
;;; (nkeymaps' LIST-OF). A declared type that mentions such a type must be expanded again when the
;;; fasl is loaded in a process that has not run the expander: the check is made through the
;;; type specifier, not through the expansion the compiler saw.

(defvar *dtsp-expansions* 0)

(deftype dtsp-list-of (type)
  (incf *dtsp-expansions*)
  (let ((name (intern (format nil "DTSP-LIST-OF-~a-P" (symbol-name type)) :cl-user)))
    (unless (fboundp name)
      (setf (fdefinition name)
            (lambda (x) (and (listp x) (every (lambda (y) (typep y type)) x)))))
    `(and list (satisfies ,name))))

(defun dtsp-compile-then-load (body)
  (let* ((dir (format nil "~a/dotcl-dtsp-~a/" (regression-temp-dir) (get-internal-real-time)))
         (src (concatenate 'string dir "dtsp.lisp"))
         (fasl (concatenate 'string dir "dtsp.fasl")))
    (ensure-directories-exist dir)
    (with-open-file (s src :direction :output :if-exists :supersede)
      (write-string body s))
    (let ((*error-output* (make-broadcast-stream)))
      (compile-file src :output-file fasl))
    ;; What a fresh process looks like: the predicate the expander defined is gone.
    (fmakunbound 'cl-user::dtsp-list-of-float-p)
    (fmakunbound 'cl-user::dtsp-list-of-integer-p)
    (unwind-protect (load fasl)
      (ignore-errors (delete-file fasl)))))

(deftest-emitting-only deftype-side-effect-predicate-in-fasl.declared-argument
  (progn
    (dtsp-compile-then-load
     "(defun dtsp-f1 (x) (declare (type (dtsp-list-of float) x)) (length x))")
    (list (funcall 'dtsp-f1 '(1.0 2.0))
          (handler-case (funcall 'dtsp-f1 '(a))
            (type-error () :type-error))))
  (2 :type-error))

(deftest-emitting-only deftype-side-effect-predicate-in-fasl.declaimed-ftype
  (progn
    (dtsp-compile-then-load
     "(declaim (ftype (function ((dtsp-list-of integer)) t) dtsp-f2))
(defun dtsp-f2 (x) (length x))")
    (list (funcall 'dtsp-f2 '(1 2 3))
          (handler-case (funcall 'dtsp-f2 '(1 a))
            (type-error () :type-error))))
  (3 :type-error))
