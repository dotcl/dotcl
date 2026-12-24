;;; A source file whose first line starts with "#!" (a script: #!/usr/bin/env dotcl) is read by LOAD and
;;; COMPILE-FILE as it is read when run as a script: that line is skipped, the line numbers stay.

(defparameter *lsl-dir*
  (let ((d (concatenate 'string (regression-temp-dir) "/load-shebang/")))
    (ensure-directories-exist d)
    d))

(defun lsl-write (name text)
  (let ((path (concatenate 'string *lsl-dir* name)))
    (with-open-file (s path :direction :output :if-exists :supersede)
      (write-string text s))
    path))

(defvar *lsl-value* nil)

(deftest load-shebang-line.load
  (let ((path (lsl-write "a.lisp" (format nil "#!/usr/bin/env dotcl~%(setq *lsl-value* (list :loaded 1 2))~%"))))
    (setq *lsl-value* nil)
    (let ((*readtable* (copy-readtable nil))) (load path))
    *lsl-value*)
  (:loaded 1 2))

(deftest load-shebang-line.crlf
  (let ((path (lsl-write "b.lisp" (format nil "#!/usr/bin/env dotcl~c~c(setq *lsl-value* :crlf)~c~c" #\Return #\Newline #\Return #\Newline))))
    (setq *lsl-value* nil)
    (let ((*readtable* (copy-readtable nil))) (load path))
    *lsl-value*)
  :crlf)

(deftest load-shebang-line.line-numbers-kept
  ;; the error is on line 3 of the file; the shebang line still counts as line 1
  (let ((path (lsl-write "c.lisp" (format nil "#!/usr/bin/env dotcl~%(setq *lsl-value* 1)~%(error \"line three\")~%"))))
    (handler-case (progn (let ((*readtable* (copy-readtable nil))) (load path)) :no-error)
      (error (e) (let ((text (princ-to-string e))) (and (search "line three" text) t)))))
  t)

(deftest-emitting-only load-shebang-line.compile-file
  (let* ((path (lsl-write "d.lisp" (format nil "#!/usr/bin/env dotcl~%(setq *lsl-value* :compiled)~%")))
         (fasl (let ((*readtable* (copy-readtable nil))) (compile-file path :output-file (concatenate 'string *lsl-dir* "d.fasl")))))
    (setq *lsl-value* nil)
    (load fasl)
    *lsl-value*)
  :compiled)

(deftest load-shebang-line.not-a-shebang-untouched
  (let ((path (lsl-write "e.lisp" (format nil "; #! in a comment~%(setq *lsl-value* :plain)~%"))))
    (setq *lsl-value* nil)
    (let ((*readtable* (copy-readtable nil))) (load path))
    *lsl-value*)
  :plain)

;;; The tests above bind *READTABLE* to a standard copy: a script run by `dotcl file.lisp` has #! made a
;;; comment in the readtable, which would hide the missing skip.
(deftest load-shebang-line.standard-readtable-has-no-shebang
  (handler-case (let ((*readtable* (copy-readtable nil))) (read-from-string (format nil "#!x~%1")))
    (error () :no-dispatch))
  :no-dispatch)
