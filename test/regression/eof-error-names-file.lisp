;;; An unbalanced file read by LOAD or COMPILE-FILE signals END-OF-FILE that says which file it was.
;;; The message used to be "Unexpected end of input in list (the "(" opened at line 2, column 10 is never
;;; closed)" and nothing else: out of a chain of systems (quickload -> a dependency -> its file) there was
;;; no way to tell which file to look at.

(defvar *eof-dir*
  (let ((dir (concatenate 'string (regression-temp-dir) "/dotcl-eof-names-file-test/")))
    (ensure-directories-exist dir)
    dir))

(defvar *eof-file* (concatenate 'string *eof-dir* "unbalanced.lisp"))

(with-open-file (o *eof-file* :direction :output :if-exists :supersede)
  (format o "(in-package :cl-user)~%(defun eof-test-f ( ~%"))

(defun eof-message (thunk)
  (handler-case (progn (funcall thunk) nil)
    (end-of-file (e) (princ-to-string e))))

(deftest eof-error-names-file.load
  (let ((m (eof-message (lambda () (load *eof-file*)))))
    (list (and (search "is never closed" m) t)
          (and (search "unbalanced.lisp" m) t)))
  (t t))

(deftest-compiled-only eof-error-names-file.compile-file
  ;; COMPILE-FILE reports a read error as a failure with the message in its report (to the error stream)
  (let* ((report (make-string-output-stream))
         (m (let ((*error-output* report) (*standard-output* report))
              (handler-case
                  (progn (compile-file *eof-file* :output-file (concatenate 'string *eof-dir* "unbalanced.fasl"))
                         (get-output-stream-string report))
                (end-of-file (e) (princ-to-string e))))))
    (list (and (search "is never closed" m) t)
          (and (search "unbalanced.lisp" m) t)))
  (t t))

(deftest eof-error-names-file.read-from-string-unchanged
  ;; READ on a string stream has no file to name
  (let ((m (eof-message (lambda () (read-from-string "(a b")))))
    (and m (null (search ".lisp" m)) t))
  t)
