;;; The shape of trivial-open-browser: a DEFVAR with a function, then a DECLAIM of a
;;; (FUNCTION (T) T) type for it, in one file that is compiled and then loaded under a
;;; handler around the LOAD, as ASDF does. The proclaimed type is checked as FUNCTION.

(defun dff-compile-and-load (body)
  (let* ((dir (format nil "~a/dotcl-dff-~a/" (regression-temp-dir) (get-internal-real-time)))
         (src (concatenate 'string dir "dff.lisp"))
         (fasl (concatenate 'string dir "dff.fasl")))
    (ensure-directories-exist dir)
    (with-open-file (s src :direction :output :if-exists :supersede)
      (write-string body s))
    (let ((*error-output* (make-broadcast-stream)))
      (compile-file src :output-file fasl))
    (unwind-protect
         (handler-case (progn (load fasl) :loaded)
           (error (c) (princ-to-string c)))
      (ignore-errors (delete-file fasl)))))

(deftest-emitting-only declaimed-function-type-fasl.defvar-then-declaim
  (dff-compile-and-load
   "(defvar *dff-a* #'car)
(declaim (type (function (t) t) *dff-a*))")
  :loaded)

(deftest-emitting-only declaimed-function-type-fasl.or-null
  (dff-compile-and-load
   "(defvar *dff-b* nil)
(declaim (type (or null (function (t) t)) *dff-b*))
(setq *dff-b* #'cdr)")
  :loaded)

(deftest-emitting-only declaimed-function-type-fasl.non-function-still-refused
  (let ((r (dff-compile-and-load
            "(declaim (type (function (t) t) *dff-c*))
(defvar *dff-c* 5)")))
    (and (stringp r) (search "proclaimed" r) t))
  t)
