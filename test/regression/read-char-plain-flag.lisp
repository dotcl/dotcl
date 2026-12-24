;;; The per-character READ-CHAR / PEEK-CHAR of a file stream (ASCII fast path) is taken only for a UTF-8 stream with
;;; a plain LF line end and no writer on the same file, which is kept as one flag. The streams that are not that
;;; (CRLF and CR line ends, a stream open for input and output, Latin-1) read as they did. A READ-CHAR whose
;;; value feeds a test is compiled with no multiple-values unwrap, since it answers one value.

(defvar *rcp-n* 0)

(defun rcp-path (bytes)
  (let ((p (format nil "~A/rcp-~D.dat" (regression-temp-dir) (incf *rcp-n*))))
    (with-open-file (o p :direction :output :if-exists :supersede :element-type '(unsigned-byte 8))
      (write-sequence (coerce bytes '(vector (unsigned-byte 8))) o))
    p))

(defun rcp-chars (p ef)
  (with-open-file (s p :external-format ef)
    (loop for c = (read-char s nil nil) while c collect (char-code c))))

(deftest read-char-plain.line-ends
  (let ((p (rcp-path '(97 13 10 98 13 99 10 100))))
    (list (rcp-chars p :utf-8)
          (rcp-chars p '(:utf-8 :newline :crlf))
          (rcp-chars p '(:utf-8 :newline :cr))
          (rcp-chars p '(:utf-8 :newline :lf))
          (rcp-chars p :latin-1)))
  ((97 13 10 98 13 99 10 100) (97 10 98 13 99 10 100) (97 10 10 98 10 99 10 100)
   (97 13 10 98 13 99 10 100) (97 13 10 98 13 99 10 100)))

(deftest read-char-plain.io-stream-shares-the-file
  (let ((p (rcp-path '(97 98 99 100))))
    (with-open-file (s p :direction :io :if-exists :overwrite :external-format :utf-8)
      (let ((a (read-char s)))
        (file-position s 0)
        (write-char #\X s)
        (file-position s 0)
        (list a (read-char s) (read-char s) (peek-char nil s) (file-position s)))))
  (#\a #\X #\b #\c 2))

(deftest read-char-plain.peek-and-read-mix
  (let ((p (rcp-path '(120 121 10 122))))
    (with-open-file (s p :external-format :utf-8)
      (list (peek-char nil s) (read-char s) (read-char s) (read-char s) (peek-char nil s) (read-char s)
            (read-char s nil :eof) (peek-char nil s nil :eof))))
  (#\x #\x #\y #\Newline #\z #\z :eof :eof))

(eval-when (:compile-toplevel :load-toplevel :execute) (setf dotcl:*save-sil* t))

(defun rcp-loop (s)
  (let ((n 0)) (declare (fixnum n))
    (loop for c = (read-char s nil nil) while c do (incf n))
    n))

(defun rcp-no-unwrap-p ()
  (let ((sil (dotcl:function-sil #'rcp-loop)))
    (and sil
         (let ((text (let ((*print-pretty* nil)) (prin1-to-string sil))))
           (and (search "(:CALL \"Runtime.ReadChar\") (:STLOC" text) t)))))

(deftest-compiled-only read-char-plain.no-unwrap-after-read-char
  (rcp-no-unwrap-p)
  t)
