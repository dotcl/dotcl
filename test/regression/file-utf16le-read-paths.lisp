;;; Reading UTF-16LE text from a file stream: READ-CHAR, PEEK-CHAR, READ-SEQUENCE and READ-LINE decode whole code
;;; units, and agree with each other and with what the byte-at-a-time decoder gave, for plain text, surrogate pairs,
;;; unpaired surrogates, an odd last byte, a byte order mark, and at the buffer boundaries.

(defvar *fu16-n* 0)

(defun fu16-units (codes)
  (loop for c in codes append (list (logand c 255) (ash c -8))))

(defun fu16-write (bytes)
  (let ((p (format nil "~A/fu16-~D.dat" (regression-temp-dir) (incf *fu16-n*))))
    (with-open-file (o p :direction :output :if-exists :supersede :element-type '(unsigned-byte 8))
      (write-sequence (coerce bytes '(vector (unsigned-byte 8))) o))
    p))

(defun fu16-by-char (p)
  (with-open-file (s p :external-format :utf-16le)
    (loop for c = (read-char s nil nil) while c collect (char-code c))))

(defun fu16-by-peek (p)
  (with-open-file (s p :external-format :utf-16le)
    (loop for c = (peek-char nil s nil nil) while c collect (progn (read-char s) (char-code c)))))

(defun fu16-by-seq (p block)
  (with-open-file (s p :external-format :utf-16le)
    (let ((buf (make-string block)) (r '()))
      (loop for n = (read-sequence buf s) while (plusp n)
            do (dotimes (i n) (push (char-code (char buf i)) r)))
      (nreverse r))))

(defun fu16-by-line (p)
  (with-open-file (s p :external-format :utf-16le)
    (let ((r '()))
      (loop (multiple-value-bind (l missing) (read-line s nil nil)
              (unless l (return))
              (loop for c across l do (push (char-code c) r))
              (unless missing (push 10 r))))
      (nreverse r))))

(defun fu16-position (p)
  (with-open-file (s p :external-format :utf-16le)
    (loop for c = (read-char s nil nil) while c)
    (file-position s)))

(defun fu16-all-agree (p)
  (let ((ref (fu16-by-char p)))
    (and (equal ref (fu16-by-peek p)) (equal ref (fu16-by-seq p 1)) (equal ref (fu16-by-seq p 7))
         (equal ref (fu16-by-seq p 65536)) (equal ref (fu16-by-line p)))))

;; (code-units characters-read file-position-at-the-end); a trailing :odd adds one stray byte
(defparameter *fu16-cases*
  '(((97 98 99) (97 98 99) 6)
    (() () 0)
    ((233) (233) 2)
    ((12354) (12354) 2)
    ((55357 56832) (55357 56832) 4)
    ((97 233 12354 55357 56832 98 10 99) (97 233 12354 55357 56832 98 10 99) 16)
    ;; a byte order mark given to an explicit :UTF-16LE is a character
    ((65279 97) (65279 97) 4)
    ;; unpaired surrogates
    ((97 55357 98) (97 65533 98) 6)
    ((97 56832 98) (97 65533 98) 6)
    ((55357 55357 56832) (65533 55357 56832) 6)
    ((55357 97) (65533 97) 4)
    ((97 55357) (97 65533) 2)
    ((56832 55357) (65533 65533) 2)))

(deftest file-utf16le.characters-and-positions
  (loop for (units chars pos) in *fu16-cases*
        always (let ((p (fu16-write (fu16-units units))))
                 (and (equal (fu16-by-char p) chars) (= (fu16-position p) pos))))
  t)

(deftest file-utf16le.all-ways-of-reading-agree
  (loop for (units) in *fu16-cases* always (fu16-all-agree (fu16-write (fu16-units units))))
  t)

(deftest file-utf16le.odd-last-byte
  (loop for (units chars) in '(((97) (97)) ((97 98) (97 98)) ((55357 56832) (55357 56832)))
        always (let ((p (fu16-write (append (fu16-units units) '(120)))))
                 (and (fu16-all-agree p) (equal (subseq (fu16-by-char p) 0 (length chars)) chars)
                      (= (length (fu16-by-char p)) (1+ (length chars))))))
  t)

(deftest file-utf16le.boundaries
  ;; A surrogate pair that starts at, just before and just after the end of the 4 KB and 64 KB read buffers.
  (loop for off in '(2045 2046 2047 2048 2049 32765 32766 32767 32768 32769 65535 65536)
        always (let* ((codes (append (loop repeat off collect 97) '(12354 55357 56832 98)))
                      (p (fu16-write (fu16-units codes))))
                 (and (fu16-all-agree p)
                      (equal (subseq (fu16-by-char p) off) '(12354 55357 56832 98))
                      (= (fu16-position p) (* 2 (+ off 4))))))
  t)

(deftest file-utf16le.unpaired-surrogate-at-a-boundary
  (loop for off in '(2047 2048 32767 32768)
        always (let* ((p (fu16-write (fu16-units (append (loop repeat off collect 97) '(55357 98))))))
                 (and (fu16-all-agree p) (equal (subseq (fu16-by-char p) off) '(65533 98)))))
  t)

(deftest file-utf16le.long-mixed-text
  (let* ((codes (loop for i below 100000
                      append (case (mod i 5) (0 '(97)) (1 '(233)) (2 '(12354)) (3 '(55357 56832)) (t '(10)))))
         (p (fu16-write (fu16-units codes)))
         (chars (fu16-by-char p)))
    (list (fu16-all-agree p) (length chars) (fu16-position p)))
  (t 120000 240000))

(defun fu16-direct () (dotnet:static "DotCL.Runtime" "Utf16DirectUnits"))
(defun fu16-block () (dotnet:static "DotCL.Runtime" "Utf16BlockChars"))

(deftest-compiled-only file-utf16le.fast-paths-are-taken
  (let* ((p (fu16-write (fu16-units '(97 233 12354 98)))) (d0 (fu16-direct)) (b0 (fu16-block)))
    (fu16-by-char p)
    (let ((d1 (fu16-direct)))
      (fu16-by-seq p 100)
      (list (- d1 d0) (plusp (- (fu16-block) b0)))))
  (4 t))
