;;; READ-CHAR on a file stream answers a multi-byte character (a UTF-8 sequence, a UTF-16LE unit or pair) from the
;;; reader's buffer directly, as it does for ASCII. FILE-POSITION after each character, the two halves of a
;;; surrogate pair, and the mix with PEEK-CHAR, UNREAD-CHAR and READ-LINE stay what the slow path gave.

(defvar *fmc-n* 0)

(defun fmc-write (bytes)
  (let ((p (format nil "~A/fmc-~D.dat" (regression-temp-dir) (incf *fmc-n*))))
    (with-open-file (o p :direction :output :if-exists :supersede :element-type '(unsigned-byte 8))
      (write-sequence (coerce bytes '(vector (unsigned-byte 8))) o))
    p))

(defparameter *fmc-utf8* '(97 195 169 227 129 130 240 159 152 128 98))
(defparameter *fmc-utf16* '(97 0 233 0 66 48 61 216 0 222 98 0))

(defun fmc-trace (p ef)
  (with-open-file (s p :external-format ef)
    (loop for c = (read-char s nil nil) while c collect (list (char-code c) (file-position s)))))

(deftest file-multibyte-read-char.utf8-positions
  (fmc-trace (fmc-write *fmc-utf8*) :utf-8)
  ((97 1) (233 3) (12354 6) (55357 6) (56832 10) (98 11)))

(deftest file-multibyte-read-char.utf16le-positions
  (fmc-trace (fmc-write *fmc-utf16*) :utf-16le)
  ((97 2) (233 4) (12354 6) (55357 6) (56832 10) (98 12)))

(deftest file-multibyte-read-char.mixed-with-peek-unread-and-lines
  (with-open-file (s (fmc-write '(97 195 169 10 227 129 130 240 159 152 128 98 10)) :external-format :utf-8)
    (list (read-char s) (peek-char nil s) (read-char s) (unread-char (code-char 233) s) (read-char s)
          (read-line s) (file-position s)
          (char-code (read-char s)) (char-code (peek-char nil s)) (char-code (read-char s)) (char-code (read-char s))
          (read-line s) (file-position s) (read-char s nil :eof)))
  (#\a #\LATIN_SMALL_LETTER_E_WITH_ACUTE #\LATIN_SMALL_LETTER_E_WITH_ACUTE nil #\LATIN_SMALL_LETTER_E_WITH_ACUTE
   "" 4 12354 55357 55357 56832 "b" 13 :eof))

(deftest file-multibyte-read-char.file-position-set-in-the-middle
  (with-open-file (s (fmc-write *fmc-utf8*) :external-format :utf-8)
    (read-char s) (read-char s) (read-char s)
    (read-char s)                       ; first half of the pair
    (file-position s 3)
    (list (char-code (read-char s)) (file-position s)))
  (12354 6))

(deftest-compiled-only file-multibyte-read-char.fast-path-is-taken
  (list (with-open-file (s (fmc-write *fmc-utf8*) :external-format :utf-8)
          (loop while (read-char s nil nil)) (dotcl:stream-multibyte-reads s))
        (with-open-file (s (fmc-write *fmc-utf16*) :external-format :utf-16le)
          (loop while (read-char s nil nil)) (dotcl:stream-multibyte-reads s))
        (with-open-file (s (fmc-write '(97 98 99)) :external-format :utf-8)
          (loop while (read-char s nil nil)) (dotcl:stream-multibyte-reads s)))
  (4 5 0))
