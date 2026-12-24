;;; RENAME-FILE returns (defaulted-new-name old-truename new-truename): the truenames have
;;; symbolic links resolved, as TRUENAME has, not just the absolute path that was given.

#-windows
(deftest rename-file.returns-truenames
  (let* ((base (regression-temp-dir/))
         (real (concatenate 'string base "rft-real/"))
         (link (concatenate 'string base "rft-link")))
    (ensure-directories-exist real)
    (ignore-errors (delete-file link))
    (dotnet:static "System.IO.Directory" "CreateSymbolicLink" link
                   (string-right-trim "/" real))
    (with-open-file (s (concatenate 'string real "a.txt") :direction :output
                       :if-exists :supersede)
      (write-char #\x s))
    (multiple-value-bind (new old-true new-true)
        (rename-file (concatenate 'string link "/a.txt") "b.txt")
      (let ((real-true (namestring (truename real))))
        (prog1 (list (and (search "rft-link" (namestring new)) t)
                     (string= (namestring old-true) (concatenate 'string real-true "a.txt"))
                     (string= (namestring new-true) (concatenate 'string real-true "b.txt"))
                     (and (probe-file (concatenate 'string real "b.txt")) t)
                     (probe-file (concatenate 'string real "a.txt")))
          (ignore-errors (delete-file (concatenate 'string real "b.txt")))
          (ignore-errors (delete-file link))))))
  (t t t t nil))

(deftest rename-file.plain-names-still-work
  (let* ((base (regression-temp-dir/))
         (a (concatenate 'string base "rfp-a.txt")))
    (with-open-file (s a :direction :output :if-exists :supersede) (write-char #\x s))
    (multiple-value-bind (new old-true new-true) (rename-file a "rfp-b.lisp")
      (prog1 (list (pathname-type new) (pathname-name old-true) (pathname-name new-true)
                   (and (probe-file (concatenate 'string base "rfp-b.lisp")) t))
        (ignore-errors (delete-file (concatenate 'string base "rfp-b.lisp"))))))
  ("lisp" "rfp-a" "rfp-b" t))
