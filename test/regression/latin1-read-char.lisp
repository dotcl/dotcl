;;; READ-CHAR, PEEK-CHAR, UNREAD-CHAR, READ-LINE and FILE-POSITION on a :LATIN-1 character file stream: every byte
;;; is the character with that code, from the plain path of the reader.

(defun %l1-file (name octets)
  (let ((path (format nil "~a/~a" (regression-temp-dir) name)))
    (with-open-file (s path :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede)
      (dolist (o octets) (write-byte o s)))
    path))

(defun %l1-all-octets () (loop for i from 0 below 256 collect i))

(deftest latin1-read-char.every-byte
  (let ((path (%l1-file "l1-all.bin" (%l1-all-octets))))
    (with-open-file (s path :external-format :latin-1)
      (let ((codes (loop for c = (read-char s nil nil) while c collect (char-code c))))
        (list (equal codes (%l1-all-octets)) (file-position s)))))
  (t 256))

(deftest latin1-read-char.positions-and-peek
  (let ((path (%l1-file "l1-pos.bin" (list 65 200 66 255 10 67 233))))
    (with-open-file (s path :external-format :latin-1)
      (let ((r '()))
        (push (char-code (peek-char nil s)) r)
        (push (file-position s) r)
        (push (char-code (read-char s)) r)
        (push (char-code (read-char s)) r)
        (push (file-position s) r)
        (push (char-code (peek-char nil s)) r)
        (let ((c (read-char s)))
          (push (char-code c) r)
          (unread-char c s)
          (push (file-position s) r)
          (push (char-code (read-char s)) r))
        (push (char-code (read-char s)) r)
        (push (file-position s) r)
        (push (length (read-line s)) r)
        (push (file-position s) r)
        (nreverse r))))
  (65 0 65 200 2 66 66 2 66 255 4 0 5))

(deftest latin1-read-char.eof
  (let ((path (%l1-file "l1-eof.bin" (list 233 65))))
    (with-open-file (s path :external-format :latin-1)
      (read-char s) (read-char s)
      (list (read-char s nil :eof) (peek-char nil s nil :none)
            (handler-case (read-char s) (end-of-file () :end-of-file)))))
  (:eof :none :end-of-file))

(deftest latin1-read-char.read-line-and-sequence
  (let ((path (%l1-file "l1-lines.bin" (list 97 233 10 255 98 10 99))))
    (with-open-file (s path :external-format :latin-1)
      (let* ((l1 (read-line s))
             (c (read-char s))
             (l2 (read-line s))
             (buf (make-string 1))
             (n (read-sequence buf s)))
        (list (map 'list #'char-code l1) (char-code c) (map 'list #'char-code l2) n (char-code (char buf 0))))))
  ((97 233) 255 (98) 1 99))

(deftest latin1-read-char.buffer-boundary
  ;; more than one 64 KB buffer of non-ASCII bytes
  (let* ((n 70000)
         (path (%l1-file "l1-big.bin" (loop for i from 0 below n collect (+ 128 (mod i 128))))))
    (with-open-file (s path :external-format :latin-1)
      (let ((bad 0) (count 0))
        (loop for c = (read-char s nil nil) while c
              do (unless (= (char-code c) (+ 128 (mod count 128))) (incf bad))
                 (incf count))
        (list bad count (file-position s)))))
  (0 70000 70000))

(deftest latin1-read-char.not-the-same-as-utf8
  (let ((path (%l1-file "l1-vs8.bin" (list 195 169))))
    (list (with-open-file (s path :external-format :latin-1)
            (list (char-code (read-char s)) (char-code (read-char s))))
          (with-open-file (s path :external-format :utf-8)
            (list (char-code (read-char s))))))
  ((195 169) (233)))
