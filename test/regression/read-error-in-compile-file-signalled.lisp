;;; A read error in a file being compiled ends COMPILE-FILE (NIL, T, T) after it is reported. It is
;;; also shown to the HANDLER-BIND handlers outside COMPILE-FILE, as SBCL does, so a tool (SLIME's
;;; compiler notes) can pick it up. It used to reach only the compiler's own handler, which
;;; turned it into the printed report. A HANDLER-CASE around COMPILE-FILE still does not see it
;;; (see cf-read-error-aborts): the compilation reports it itself and returns.

(defun %cfr-file (text)
  (let ((path (merge-pathnames (format nil "dotcl-cfr-~d.lisp" (dotcl:getpid))
                               (dotnet:static "System.IO.Path" "GetTempPath"))))
    (with-open-file (s path :direction :output :if-exists :supersede)
      (write-string text s))
    path))

(defun %cfr-compile (text)
  (let* ((path (%cfr-file text)) (fasl (compile-file-pathname path)) (seen nil))
    (unwind-protect
         (multiple-value-bind (out warnings-p failure-p)
             (let ((*error-output* (make-broadcast-stream)))
               (handler-bind ((error (lambda (c) (push (type-of c) seen))))
                 (compile-file path :output-file fasl)))
           (list (and out t) warnings-p failure-p (reverse seen)))
      (when (probe-file path) (delete-file path))
      (when (probe-file fasl) (delete-file fasl)))))

(deftest-emitting-only read-error-in-compile-file-signalled.end-of-file
  (%cfr-compile (format nil "(defun cfr-a () 1)~%(defun cfr-b (x) (let ((y 1) x)"))
  (nil t t (end-of-file)))

(deftest-emitting-only read-error-in-compile-file-signalled.reader-error
  (%cfr-compile (format nil "(defun cfr-c () 1)~%(defun cfr-d () #<bad)"))
  (nil t t (reader-error)))

(deftest-emitting-only read-error-in-compile-file-signalled.a-good-file-is-unchanged
  (%cfr-compile (format nil "(defun cfr-e () 1)~%(defun cfr-f () 2)"))
  (t nil nil nil))

(deftest-emitting-only read-error-in-compile-file-signalled.handler-case-does-not-see-it
  (let* ((path (%cfr-file (format nil "(defun cfr-g () 1)~%(defun cfr-h (")))
         (fasl (compile-file-pathname path)))
    (unwind-protect
         (let ((*error-output* (make-broadcast-stream)))
           (multiple-value-bind (out warnings-p failure-p)
               (handler-case (compile-file path :output-file fasl)
                 (error () (values :signalled nil nil)))
             (list out warnings-p failure-p)))
      (when (probe-file path) (delete-file path))
      (when (probe-file fasl) (delete-file fasl))))
  (nil t t))

;; The same HANDLER-CASE run by the tree-walk interpreter (also how a top level form that is
;; not compiled runs) does not see it either.
(deftest-emitting-only read-error-in-compile-file-signalled.interpreted-handler-case
  (let* ((path (%cfr-file "(defun cfr-g (x) (let ((y 1) x)"))
         (fasl (compile-file-pathname path)))
    (unwind-protect
         (let ((dotcl:*evaluator-mode* :interpret)
               (*error-output* (make-broadcast-stream)))
           (funcall (eval '(lambda (path fasl)
                            (handler-case (multiple-value-list (compile-file path :output-file fasl))
                              (error () :caught))))
                    path fasl))
      (when (probe-file path) (delete-file path))
      (when (probe-file fasl) (delete-file fasl))))
  (nil t t))
