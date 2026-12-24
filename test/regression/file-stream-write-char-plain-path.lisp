;;; WRITE-CHAR, TERPRI and FRESH-LINE on an open character file stream, with no pretty-printer block open,
;;; write straight through the stream's column-tracking writer. The counter is the number of calls that path
;;; answered; everything else (a CRLF external format, a pretty-printer block, an :io stream, a string stream)
;;; keeps its old answer and counts nothing. What lands in the file and the column are compared with the text
;;; the same writes produce on a string stream.

(defvar *fswc-n* 0)

(defun fswc-path ()
  (format nil "~A/fswc-~D-~D.txt"
          (string-right-trim "/\\" (dotnet:static "System.IO.Path" "GetTempPath"))
          (incf *fswc-n*) (random 1000000)))

(defun fswc-slurp (p)
  (with-open-file (s p :external-format :utf-8)
    (let ((str (make-string (file-length s))))
      (subseq str 0 (read-sequence str s)))))

(defmacro fswc-with ((s &rest open-args) &body body)
  `(let ((p (fswc-path)))
     (unwind-protect
          (progn (with-open-file (,s p :direction :output :if-exists :supersede :external-format :utf-8 ,@open-args)
                   ,@body)
                 (fswc-slurp p))
       (when (probe-file p) (delete-file p)))))

(defun fswc-workout (s)
  (write-char #\a s)
  (write-string "" s)
  (write-char #\Newline s)
  (fresh-line s)
  (write-string "xy" s)
  (fresh-line s)
  (terpri s)
  (write-string "line one" s)
  (write-char #\Newline s)
  (write-string "multi
line" s)
  (write-char (code-char 26085) s)
  (write-char (code-char 55357) s)
  (write-char (code-char 56832) s)
  (let ((*print-base* 16) (*print-radix* t) (*print-pretty* nil)) (princ 255 s))
  (let ((*print-base* 2) (*print-radix* nil) (*print-pretty* t)) (princ 5 s))
  (format s "~&[~10T]")
  (write-char #\z s)
  (format s "~5,'0D~%" 42)
  (write-char #\Newline s))

(deftest file-stream-write-char-plain-path.same-text-as-a-string-stream
  (let ((expected (with-output-to-string (o) (fswc-workout o))))
    (list (string= expected (fswc-with (s) (fswc-workout s)))
          (string= expected (fswc-with (s :element-type 'character) (fswc-workout s)))))
  (t t))

(deftest file-stream-write-char-plain-path.counts-and-columns
  (let ((p (fswc-path)))
    (unwind-protect
         (let ((hits 0))
           (with-open-file (s p :direction :output :if-exists :supersede :external-format :utf-8)
             (dotimes (i 1000) (write-char #\a s))
             (terpri s)
             (write-char #\b s) (write-char #\c s)
             ;; the column the plain path kept: ~6T pads from column 2 to column 6, then 3 spaces after "x"
             (format s "~6T|")
             (fresh-line s) (fresh-line s)
             (write-char #\d s) (terpri s)
             (format s "~3T|~%")
             (setq hits (dotcl:stream-fast-writes s)))
           (list (>= hits 1005)
                 (let ((txt (fswc-slurp p)))
                   (list (length txt) (subseq txt 1001 (+ 1001 8)) (subseq txt (- (length txt) 8))))))
      (when (probe-file p) (delete-file p))))
  (t (1016 "bc    |
" "
d
   |
")))

(deftest file-stream-write-char-plain-path.empty-and-trailing-newline
  (list (fswc-with (s))
        (fswc-with (s) (write-string "" s))
        (fswc-with (s) (terpri s))
        (fswc-with (s) (write-char #\a s) (fresh-line s))
        (fswc-with (s) (write-char #\a s) (terpri s) (fresh-line s)))
  ("" "" "
" "a
" "a
"))

(deftest file-stream-write-char-plain-path.not-taken-elsewhere
  (let ((p (fswc-path)))
    (unwind-protect
         (list
          ;; a CRLF external format translates the newline
          (progn (with-open-file (s p :direction :output :if-exists :supersede
                                      :external-format '(:utf-8 :newline :crlf))
                   (write-char #\a s) (terpri s) (write-char #\b s)
                   (unless (zerop (dotcl:stream-fast-writes s)) (error "plain path on a CRLF stream")))
                 (with-open-file (s p :element-type '(unsigned-byte 8))
                   (let ((v (make-array 5)))
                     (read-sequence v s) (coerce v 'list))))
          ;; a byte stream is not a character stream
          (with-open-file (s p :direction :output :if-exists :supersede :element-type '(unsigned-byte 8))
            (handler-case (progn (write-char #\a s) :no-error) (type-error () :type-error)))
          ;; a closed stream
          (let ((s (open p :direction :output :if-exists :supersede)))
            (close s)
            (handler-case (progn (write-char #\a s) :no-error) (stream-error () :stream-error)))
          ;; an :io stream
          (with-open-file (s p :direction :io :if-exists :supersede)
            (write-char #\q s) (terpri s) (file-position s 0)
            (list (read-char s) (char-code (read-char s)) (dotcl:stream-fast-writes s)))
          ;; a string stream
          (let ((o (make-string-output-stream)))
            (write-char #\x o) (terpri o) (fresh-line o) (list (get-output-stream-string o) (dotcl:stream-fast-writes o))))
      (when (probe-file p) (delete-file p))))
  ((97 13 10 98 nil) :type-error :stream-error (#\q 10 0) ("x
" 0)))
