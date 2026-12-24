;;; PRINC / PRIN1 / WRITE of a character (or a bignum) to a file stream takes the same plain
;;; path as a string or a fixnum: the text goes to the stream's writer and is not flushed to the
;;; file after every object. It used to take the long way, which flushed each time: a system
;;; call, 2 microseconds a character (an editor saving a file character by character).

(defun %pcf-path (name)
  (merge-pathnames (format nil "dotcl-pcf-~d-~a.txt" (dotcl:getpid) name)
                   (dotnet:static "System.IO.Path" "GetTempPath")))

(defun %pcf-visible (path)
  "How many characters of PATH are on disk now."
  (with-open-file (in path) (length (read-line in nil ""))))

(deftest princ-char-to-file-stream.content
  (let ((path (%pcf-path "content")))
    (unwind-protect
         (progn
           (with-open-file (out path :direction :output :if-exists :supersede)
             (princ #\a out) (princ #\Newline out) (prin1 #\b out) (princ #\Space out)
             (prin1 #\Space out) (princ (expt 10 25) out) (prin1 (- (expt 10 25)) out)
             (write #\c :stream out :escape nil) (write #\c :stream out :escape t))
           (with-open-file (in path)
             (list (read-line in) (read-line in))))
      (when (probe-file path) (delete-file path))))
  ("a" "#\\b #\\ 10000000000000000000000000-10000000000000000000000000c#\\c"))

(deftest princ-char-to-file-stream.printed-like-a-string-stream
  (let ((path (%pcf-path "same")))
    (unwind-protect
         (list (let ((s (with-output-to-string (o) (princ #\x o) (prin1 #\y o) (princ (expt 2 70) o))))
                 s)
               (progn (with-open-file (out path :direction :output :if-exists :supersede)
                        (princ #\x out) (prin1 #\y out) (princ (expt 2 70) out))
                      (with-open-file (in path) (read-line in))))
      (when (probe-file path) (delete-file path))))
  ("x#\\y1180591620717411303424" "x#\\y1180591620717411303424"))

(deftest princ-char-to-file-stream.buffered-like-write-string
  (let ((path (%pcf-path "buffered")))
    (unwind-protect
         (with-open-file (out path :direction :output :if-exists :supersede)
           (write-string "abc" out)
           (let ((after-string (%pcf-visible path)))
             (princ #\d out)
             (list (= after-string (%pcf-visible path))
                   (progn (finish-output out) (%pcf-visible path)))))
      (when (probe-file path) (delete-file path))))
  (t 4))
