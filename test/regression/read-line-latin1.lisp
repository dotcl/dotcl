;;; READ-LINE on a :LATIN-1 (:ISO-8859-1) file takes a line that lies in the byte buffer straight from the bytes, as it
;;; does for :UTF-8. The result is what the character-by-character reader gives: every byte value, LF / CRLF / no final
;;; newline / empty lines, lines across the 64 KB buffer boundary and 8191 / 8192 / 8193 bytes long, the second value,
;;; UNREAD-CHAR / PEEK-CHAR mixed in, FILE-POSITION. :ASCII is unchanged.

(defvar *rl1-file* (format nil "~a/dotcl-rl1-~D.bin" (regression-temp-dir) (random 1000000000 (make-random-state t))))

(defun %rl1-write (octets)
  (with-open-file (o *rl1-file* :direction :output :if-exists :supersede :element-type '(unsigned-byte 8))
    (write-sequence octets o)))

(defun %rl1-octets (&rest parts)
  "A vector of octets from numbers, strings (their char-codes) and (n . byte) runs."
  (let ((out (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
    (dolist (p parts out)
      (cond ((integerp p) (vector-push-extend p out))
            ((stringp p) (loop for c across p do (vector-push-extend (char-code c) out)))
            ((and (consp p) (integerp (cdr p))) (dotimes (i (car p)) (vector-push-extend (cdr p) out)))
            ((listp p) (dolist (b p) (vector-push-extend b out)))))))

(defun %rl1-oracle (ef)
  "The lines and the missing-newline flags, from READ-CHAR (which does not use the line fast path)."
  (with-open-file (s *rl1-file* :external-format ef)
    (let ((lines '()) (cur (make-string-output-stream)) (any nil))
      (loop for c = (read-char s nil nil)
            while c
            do (setq any t)
               (if (char= c #\Newline)
                   (progn (push (cons (get-output-stream-string cur) nil) lines) (setq any nil))
                   (write-char c cur)))
      (when any (push (cons (get-output-stream-string cur) t) lines))
      (nreverse lines))))

(defun %rl1-lines (ef)
  (with-open-file (s *rl1-file* :external-format ef)
    (loop for (line missing) = (multiple-value-list (read-line s nil nil))
          while line collect (cons line missing))))

(defun %rl1-same (ef)
  (equal (%rl1-oracle ef) (%rl1-lines ef)))

(defmacro %rl1-with-file ((&rest parts) &body body)
  `(progn (%rl1-write (%rl1-octets ,@parts))
          (unwind-protect (progn ,@body) (ignore-errors (delete-file *rl1-file*)))))

(deftest read-line-latin1.every-byte-value
  (let ((all (loop for b from 0 below 256 unless (= b 10) collect b)))
    (%rl1-write (%rl1-octets (coerce all 'list) 10 (coerce (reverse all) 'list) 10 (coerce all 'list)))
    (unwind-protect
         (list (%rl1-same :latin-1)
               (equal (mapcar #'car (%rl1-lines :latin-1))
                      (list (coerce (mapcar #'code-char all) 'string)
                            (coerce (mapcar #'code-char (reverse all)) 'string)
                            (coerce (mapcar #'code-char all) 'string)))
               (equal (mapcar #'cdr (%rl1-lines :latin-1)) '(nil nil t)))
      (ignore-errors (delete-file *rl1-file*))))
  (t t t))

(deftest read-line-latin1.line-shapes
  (%rl1-with-file ("one" 10 "" 10 "crlf" 13 10 13 10 "last, no newline")
    (list (%rl1-same :latin-1)
          (mapcar (lambda (c) (list (length (car c)) (cdr c))) (%rl1-lines :latin-1))))
  (t ((3 nil) (0 nil) (5 nil) (1 nil) (16 t))))

(deftest read-line-latin1.shapes-values
  (%rl1-with-file ("one" 10 10 "crlf" 13 10 "z")
    (mapcar (lambda (c) (list (length (car c)) (cdr c))) (%rl1-lines :latin-1)))
  ((3 nil) (0 nil) (5 nil) (1 t)))

(deftest read-line-latin1.buffer-boundary
  (let ((r '()))
    (dolist (n '(8191 8192 8193 65534 65535 65536 65537 131071 131072))
      (%rl1-write (%rl1-octets (cons n 65) 10 "tail" 10 (cons n 233) 10 "end"))
      (push (and (%rl1-same :latin-1)
                 (equal (mapcar (lambda (c) (length (car c))) (%rl1-lines :latin-1)) (list n 4 n 3)))
            r))
    (ignore-errors (delete-file *rl1-file*))
    (nreverse r))
  (t t t t t t t t t))

(deftest read-line-latin1.aliases
  (%rl1-with-file ("abc" 233 "d" 10 '(3 . 255) 10)
    (let ((base (%rl1-lines :latin-1)))
      (list (equal base (%rl1-lines :iso-8859-1)) (equal base (%rl1-lines :latin1))
            (equal base (%rl1-lines :iso8859-1)) (equal base (%rl1-oracle :latin-1))
            (char-code (char (car (first base)) 3)))))
  (t t t t 233))

(deftest read-line-latin1.ascii-lines
  (let ((r (quote ())))
    (dolist (n (quote (100 8191 8192 8193 65535 65536 65537)))
      (%rl1-write (%rl1-octets (cons n 66) 10 "tail" 10 "" 10 "x" 13 10 "no newline"))
      (push (and (%rl1-same :ascii) (%rl1-same :us-ascii)
                 (equal (mapcar (lambda (c) (length (car c))) (%rl1-lines :ascii)) (list n 4 0 2 10)))
            r))
    (ignore-errors (delete-file *rl1-file*))
    (nreverse r))
  (t t t t t t t))

(deftest read-line-latin1.ascii-unchanged
  (%rl1-with-file ("abc" 200 "d" 10 "plain" 10 '(3 . 255))
    (list (%rl1-same :ascii) (%rl1-same :us-ascii) (length (car (first (%rl1-lines :ascii))))))
  (t t 5))

(deftest read-line-latin1.mixed-with-char-reads
  (%rl1-with-file ("first" 233 10 "second" 10 "third" 10 "fourth" 10)
    (with-open-file (s *rl1-file* :external-format :latin-1)
      (let* ((a (read-line s))
             (c (peek-char nil s))
             (b (read-char s))
             (_ (unread-char b s))
             (d (read-line s))
             (e (read-char s))
             (f (read-line s)))
        (declare (ignore _))
        (list (length a) (char-code (char a 5)) c d e f (read-line s nil :eof) (read-line s nil :eof)))))
  (6 233 #\s "second" #\t "hird" "fourth" :eof))

(deftest read-line-latin1.file-position
  (%rl1-with-file ("abc" 233 10 "de" 10 "fghi" 10)
    (with-open-file (s *rl1-file* :external-format :latin-1)
      (let ((p0 (file-position s)))
        (read-line s)
        (let ((p1 (file-position s)))
          (read-line s)
          (let ((p2 (file-position s)))
            (file-position s 5)
            (let ((again (read-line s)))
              (list p0 p1 p2 again (file-position s) (read-line s) (file-length s))))))))
  (0 5 8 "de" 8 "fghi" 13))
