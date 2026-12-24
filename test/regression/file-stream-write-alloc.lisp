;;; WRITE-CHAR and WRITE-STRING to a file stream allocate nothing per call: the column-counting
;;; writer used to make a string of every span it wrote (24 bytes for one character).

(defparameter *fswa-path*
  (format nil "~A/dotcl-fswa-~D.txt"
          (or (dotcl:getenv "TMPDIR") "/tmp") (random 1000000000)))

(defun %fswa-bytes-per-op (thunk n)
  (funcall thunk)
  (/ (min-allocated-bytes thunk 5) (float n)))

(deftest-compiled-only file-stream-write-alloc.per-call
  (let ((rows nil))
    (with-open-file (o *fswa-path* :direction :output :if-exists :supersede)
      (dolist (spec (list (list "write-char" (lambda () (dotimes (i 1000) (write-char #\a o))))
                          (list "write-string" (lambda () (dotimes (i 1000) (write-string "ab" o))))
                          (list "terpri" (lambda () (dotimes (i 1000) (terpri o))))))
        (let ((got (%fswa-bytes-per-op (second spec) 1000)))
          (when (> got 4) (push (list (first spec) got) rows)))))
    (delete-file *fswa-path*)
    rows)
  nil)

(deftest file-stream-write-alloc.contents
  (progn
    (with-open-file (o *fswa-path* :direction :output :if-exists :supersede)
      (dotimes (i 3) (write-char #\a o))
      (write-string "xyz" o) (terpri o) (write-string "tail" o))
    (prog1 (with-open-file (in *fswa-path*) (list (read-line in) (read-line in)))
      (delete-file *fswa-path*)))
  ("aaaxyz" "tail"))
