;;; DESCRIBE of a function loaded from a file names the file ("Source file: ..."), as SBCL's does:
;;; the line SLIME's describe shows next to the lambda list.

(defun %dsf-describe (object)
  (with-output-to-string (s) (describe object s)))

(deftest describe-function-source-file.loaded-function
  (let ((path (merge-pathnames (format nil "dotcl-dsf-~d.lisp" (dotcl:getpid))
                               (dotnet:static "System.IO.Path" "GetTempPath"))))
    (unwind-protect
         (progn
           (with-open-file (s path :direction :output :if-exists :supersede)
             (write-string "(defun dsf-loaded (a) a)" s))
           (load path)
           (let* ((by-name (%dsf-describe 'dsf-loaded))
                  (by-object (%dsf-describe #'dsf-loaded))
                  (file (file-namestring path)))
             (list (and (search "Source file: " by-name) (search file by-name) t)
                   (and (search "Source file: " by-object) (search file by-object) t))))
      (when (probe-file path) (delete-file path))))
  (t t))

(deftest describe-function-source-file.no-file-no-line
  (list (search "Source file:" (%dsf-describe (lambda (x) x)))
        (search "Source file:" (%dsf-describe 'mapcar)))
  (nil nil))
