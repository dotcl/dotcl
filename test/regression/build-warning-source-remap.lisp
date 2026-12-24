;;; A project build compiles its sources as one concatenated file. A warning the compiler prints for a form of it names the source
;;; file and the line in it, not the concatenated file and its line (as a compile error already does). Outside a build nothing
;;; changes: a warning names the file compiled.

(defun %bwr-write (path text)
  (with-open-file (s path :direction :output :if-exists :supersede) (write-string text s)))

(defun %bwr-run (remap)
  (let* ((dir (format nil "~a/dotcl-bwr-~a/" (regression-temp-dir) (get-internal-real-time)))
         (a (concatenate 'string dir "a.lisp")) (b (concatenate 'string dir "b.lisp"))
         (c (concatenate 'string dir "c.lisp")) (fasl (concatenate 'string dir "c.fasl")))
    (ensure-directories-exist dir)
    ;; a.lisp has 3 lines (4 with the newline counted as the start of b), b.lisp's form is on its 2nd line
    (%bwr-write a (format nil "(defun bwr-a () 1)~%(defun bwr-a2 () 2)~%(defun bwr-a3 () 3)~%"))
    (%bwr-write b (format nil "(defun bwr-b () 1)~%(defun bwr-bad (x) (let ((unused 1)) x))~%"))
    (%bwr-write c (concatenate 'string (format nil "(defun bwr-a () 1)~%(defun bwr-a2 () 2)~%(defun bwr-a3 () 3)~%")
                               (format nil "(defun bwr-b () 1)~%(defun bwr-bad (x) (let ((unused 1)) x))~%")))
    (unwind-protect
         (progn
           (if remap
               (dotnet:static "DotCL.Runtime" "SetBuildWarningRemapForTest" c (format nil "~a~%~a" a b))
               (dotnet:static "DotCL.Runtime" "SetBuildWarningRemapForTest" c ""))
           (let ((text (with-output-to-string (e) (let ((*error-output* e)) (compile-file c :output-file fasl)))))
             (list (and (search "STYLE-WARNING: The variable UNUSED is defined but never used." text) t)
                   (and (search "b.lisp:2" text) t) (and (search "c.lisp" text) t) (and (search "in: DEFUN BWR-BAD" text) t))))
      (dotnet:static "DotCL.Runtime" "SetBuildWarningRemapForTest" c "")
      (ignore-errors (delete-file fasl)))))

(deftest-emitting-only build-warning-source-remap.remapped
  (%bwr-run t)
  (t t nil t))

(deftest-emitting-only build-warning-source-remap.not-in-a-build
  (%bwr-run nil)
  (t nil t t))
