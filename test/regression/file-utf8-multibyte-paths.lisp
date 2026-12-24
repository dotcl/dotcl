;;; Reading UTF-8 text with multi-byte characters from a file stream: READ-CHAR, PEEK-CHAR, READ-SEQUENCE and
;;; READ-LINE decode a whole character at a time, and agree with each other and with what the byte-at-a-time
;;; decoder gave, for valid text, for text that is cut off or malformed, and at the buffer boundaries.

(defvar *fu8-n* 0)

(defun fu8-write (bytes)
  (let ((p (format nil "~A/fu8-~D.dat" (regression-temp-dir) (incf *fu8-n*))))
    (with-open-file (o p :direction :output :if-exists :supersede :element-type '(unsigned-byte 8))
      (write-sequence (coerce bytes '(vector (unsigned-byte 8))) o))
    p))

(defun fu8-by-char (p)
  (with-open-file (s p :external-format :utf-8)
    (loop for c = (read-char s nil nil) while c collect (char-code c))))

(defun fu8-by-peek (p)
  (with-open-file (s p :external-format :utf-8)
    (loop for c = (peek-char nil s nil nil) while c collect (progn (read-char s) (char-code c)))))

(defun fu8-by-seq (p block)
  (with-open-file (s p :external-format :utf-8)
    (let ((buf (make-string block)) (r '()))
      (loop for n = (read-sequence buf s) while (plusp n)
            do (dotimes (i n) (push (char-code (char buf i)) r)))
      (nreverse r))))

(defun fu8-by-line (p)
  (with-open-file (s p :external-format :utf-8)
    (let ((r '()))
      (loop (multiple-value-bind (l missing) (read-line s nil nil)
              (unless l (return))
              (loop for c across l do (push (char-code c) r))
              (unless missing (push 10 r))))
      (nreverse r))))

(defun fu8-position (p)
  (with-open-file (s p :external-format :utf-8)
    (loop for c = (read-char s nil nil) while c)
    (file-position s)))

(defun fu8-all-agree (p)
  (let ((ref (fu8-by-char p)))
    (and (equal ref (fu8-by-peek p)) (equal ref (fu8-by-seq p 1)) (equal ref (fu8-by-seq p 7))
         (equal ref (fu8-by-seq p 65536)) (equal ref (fu8-by-line p)))))

;; (bytes characters-read file-position-at-the-end)
(defparameter *fu8-cases*
  '(((97 98 99) (97 98 99) 3)
    (() () 0)
    ((195 169) (233) 2)
    ((227 129 130) (12354) 3)
    ((240 159 152 128) (55357 56832) 4)
    ((97 195 169 227 129 130 240 159 152 128 98 10 99) (97 233 12354 55357 56832 98 10 99) 13)
    ;; cut off at the end of the file
    ((97 195) (97 65533) 1)
    ((97 227 129) (97 65533) 1)
    ((97 240 159 152) (97 65533) 1)
    ;; malformed
    ((97 128 98) (97 65533 98) 3)
    ((192 128) (65533 65533) 2)
    ((224 128 128) (65533 65533 65533) 3)
    ((237 160 128) (65533 65533 65533) 3)
    ((245 128 128 128) (65533 65533 65533 65533) 4)
    ((97 255 98) (97 65533 98) 3)
    ((227 97 98) (65533 97 98) 3)
    ((227 227 129 130) (65533 12354) 4)
    ((194 97) (65533 97) 2)
    ((227 10 129) (65533 10 65533) 3)
    ;; a byte order mark given to an explicit :UTF-8 is a character
    ((239 187 191 97) (65279 97) 4)))

(deftest file-utf8.characters-and-positions
  (loop for (bytes chars pos) in *fu8-cases*
        always (let ((p (fu8-write bytes)))
                 (and (equal (fu8-by-char p) chars) (= (fu8-position p) pos))))
  t)

(deftest file-utf8.all-ways-of-reading-agree
  (loop for (bytes) in *fu8-cases* always (fu8-all-agree (fu8-write bytes)))
  t)

(deftest file-utf8.boundaries
  ;; A multi-byte sequence, and a surrogate pair, that start at, just before and just after the end of the 4 KB and
  ;; 64 KB read buffers, then an ASCII byte.
  (loop for off in '(4093 4094 4095 4096 4097 65533 65534 65535 65536 65537 131071 131072)
        always (let* ((bytes (append (loop repeat off collect 97) '(227 129 130 240 159 152 128 98)))
                      (p (fu8-write bytes)))
                 (and (fu8-all-agree p)
                      (equal (subseq (fu8-by-char p) off) '(12354 55357 56832 98))
                      (= (fu8-position p) (+ off 8)))))
  t)

(deftest file-utf8.cut-off-at-a-boundary
  (let* ((bytes (append (loop repeat 65535 collect 97) '(227 129))) (p (fu8-write bytes)))
    (list (fu8-all-agree p) (subseq (fu8-by-char p) 65535)))
  (t (65533)))

(deftest file-utf8.long-mixed-text
  (let* ((bytes (loop for i below 200000
                      append (case (mod i 5) (0 '(97)) (1 '(195 169)) (2 '(227 129 130)) (3 '(240 159 152 128)) (t '(10)))))
         (p (fu8-write bytes))
         (chars (fu8-by-char p)))
    (list (fu8-all-agree p) (length chars) (fu8-position p)))
  (t 240000 440000))

(defun fu8-direct () (dotnet:static "DotCL.Runtime" "Utf8DirectSequences"))
(defun fu8-block () (dotnet:static "DotCL.Runtime" "Utf8BlockChars"))

(deftest-compiled-only file-utf8.multibyte-paths-are-taken
  (let* ((p (fu8-write '(97 195 169 227 129 130 240 159 152 128 98))) (a (fu8-write '(97 98 99)))
         (d0 (fu8-direct)) (b0 (fu8-block)))
    (fu8-by-char p)                       ; three multi-byte characters, one at a time
    (let ((d1 (fu8-direct)))
      (fu8-by-seq p 100)                  ; in one block
      (fu8-by-char a) (fu8-by-seq a 100)  ; ASCII only: neither path
      (list (- d1 d0) (plusp (- (fu8-block) b0)) (= (fu8-direct) d1))))
  (3 t t))
