;;; PRIN1 and PRINT of a list to a file stream no longer flush the stream after every object (PRINC and WRITE
;;; already did not): the stream's buffer goes out when it fills, on FINISH-OUTPUT and on close. A flush
;;; each time was a system call per object: 3 microseconds of 5.8 for a 10-element list.

(defvar *fspnf-n* 0)

(defun fspnf-path ()
  (format nil "~A/fspnf-~D-~D.txt"
          (string-right-trim "/\\" (dotnet:static "System.IO.Path" "GetTempPath"))
          (incf *fspnf-n*) (random 1000000)))

(defun fspnf-slurp (p)
  (with-open-file (s p :external-format :utf-8)
    (let ((str (make-string (file-length s)))) (subseq str 0 (read-sequence str s)))))

(deftest file-stream-print-no-flush.flushes-do-not-grow-with-the-objects
  (let ((p (fspnf-path)))
    (unwind-protect
         (with-open-file (s p :direction :output :if-exists :supersede :external-format :utf-8)
           (dotimes (i 1000) (prin1 (list :a i "b" 'c) s) (terpri s))
           (dotimes (i 1000) (print (list i 2.5d0 #(1 2)) s))
           (dotimes (i 1000) (princ (list i) s) (write (list i) :stream s))
           (< (dotcl:stream-flush-count s) 10))
      (when (probe-file p) (delete-file p))))
  t)

(deftest file-stream-print-no-flush.text-is-complete-after-close-and-after-finish-output
  (let ((p (fspnf-path)) (expected (with-output-to-string (o)
                                     (prin1 '(1 "two" :three) o) (print '(4 5) o) (princ '(6) o)
                                     (write '(7) :stream o) (terpri o))))
    (unwind-protect
         (list (progn (with-open-file (s p :direction :output :if-exists :supersede :external-format :utf-8)
                        (prin1 '(1 "two" :three) s) (print '(4 5) s) (princ '(6) s) (write '(7) :stream s) (terpri s))
                      (string= expected (fspnf-slurp p)))
               (with-open-file (s p :direction :output :if-exists :supersede :external-format :utf-8)
                 (prin1 '(1 2 3) s)
                 (finish-output s)
                 (list (file-length s) (fresh-line s) (print '(9) s) (progn (finish-output s) (> (file-length s) 7)))))
      (when (probe-file p) (delete-file p))))
  (t (7 t (9) t)))

(deftest file-stream-print-no-flush.japanese-and-pretty-and-line-state
  (let ((p (fspnf-path))
        (obj (list (coerce (list (code-char #x65E5) (code-char #x672C) (code-char #x8A9E)) (quote string)) (code-char 55357) '(a (b (c))) 1/3 1.5d0)))
    (unwind-protect
         (let ((expected (let ((*print-pretty* t)) (with-output-to-string (o) (prin1 obj o) (print obj o))))
               (got (progn (with-open-file (s p :direction :output :if-exists :supersede :external-format :utf-8)
                             (let ((*print-pretty* t)) (prin1 obj s) (print obj s)))
                           (fspnf-slurp p))))
           (list (string= expected got)
                 (with-open-file (s p :direction :output :if-exists :supersede)
                   (print '(1) s) (list (fresh-line s) (fresh-line s)))))
      (when (probe-file p) (delete-file p))))
  (t (t nil)))
