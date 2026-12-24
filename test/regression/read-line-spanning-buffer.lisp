;;; READ-LINE takes an ASCII line that crosses many read buffers in blocks, and still
;;; agrees with READ-CHAR on the text, MISSING-NEWLINE-P and FILE-POSITION.

(defun %rls-path (name)
  (regression-temp-file (format nil "~a-~a" name (random 1000000))))

(defun %rls-write (path text)
  (with-open-file (o path :direction :output :if-exists :supersede :external-format :utf-8)
    (write-string text o))
  path)

(defun %rls-lines-by-read-line (path)
  (with-open-file (s path :external-format :utf-8)
    (loop for (line missing) = (multiple-value-list (read-line s nil nil))
          while line collect (list line missing (file-position s)))))

(defun %rls-lines-by-read-char (path)
  (with-open-file (s path :external-format :utf-8)
    (let ((out '()) (acc '()) (got nil) (nl nil))
      (loop
        (let ((c (read-char s nil nil)))
          (cond ((null c)
                 (when got
                   (push (list (coerce (nreverse acc) 'string) (not nl) (file-position s)) out))
                 (return))
                ((char= c #\Newline)
                 (push (list (coerce (nreverse acc) 'string) nil (file-position s)) out)
                 (setf acc '() got nil nl nil))
                (t
                 (setf got t nl nil)
                 (push c acc)))))
      (nreverse out))))

(defun %rls-same (text)
  (let ((path (%rls-write (%rls-path "rls") text)))
    (unwind-protect
         (equal (%rls-lines-by-read-line path) (%rls-lines-by-read-char path))
      (ignore-errors (delete-file path)))))

(deftest read-line-spanning-buffer.ascii
  (%rls-same (make-string 70000 :initial-element #\a))
  t)

(deftest read-line-spanning-buffer.ascii-then-short
  (%rls-same (format nil "~a~%short~%~a~%"
                     (make-string 70000 :initial-element #\a)
                     (make-string 70000 :initial-element #\b)))
  t)

(deftest read-line-spanning-buffer.non-ascii-after-long-ascii
  (%rls-same (format nil "~a~a~a~%tail~%"
                     (make-string 70000 :initial-element #\a)
                     (code-char 233)
                     (make-string 70000 :initial-element #\b)))
  t)

(deftest read-line-spanning-buffer.takes-the-block-path
  (let ((path (%rls-write (%rls-path "rls") (make-string 70000 :initial-element #\a))))
    (unwind-protect
         (with-open-file (s path :external-format :utf-8)
           (let ((before (dotcl:stream-spanning-lines s)))
             (multiple-value-bind (line missing) (read-line s nil nil)
               (list (> (dotcl:stream-spanning-lines s) before)
                     (length line) missing))))
      (ignore-errors (delete-file path))))
  (t 70000 t))
