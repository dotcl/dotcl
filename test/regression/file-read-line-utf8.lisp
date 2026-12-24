;;; READ-LINE on a UTF-8 file whose line lies wholly in the reader's byte buffer decodes it in one pass into
;;; the result. These tests pin what comes out for every kind of line and every way of mixing the call with
;;; the other reads. Files are written as octets and read back as UTF-8, so nothing depends on the platform's
;;; newline or its default encoding. A character here is a UTF-16 unit (CHAR-CODE-LIMIT is 65536): a 4-byte
;;; UTF-8 sequence reads as a surrogate pair, and the tests write it that way.

(defun %str (&rest parts)
  (apply (function concatenate) (quote string)
         (mapcar (lambda (p) (if (integerp p) (string (code-char p)) p)) parts)))

(defvar *frl-n* 0)

(defun %frl-path (name)
  (format nil "~A/frl-~A-~D.dat" (regression-temp-dir) name (incf *frl-n*)))

(defun %frl-write-octets (path octets)
  (with-open-file (o path :direction :output :if-exists :supersede :element-type '(unsigned-byte 8))
    (dolist (b octets) (write-byte b o)))
  path)

(defun %frl-utf8-octets (string)
  (let ((out '()) (i 0) (n (length string)))
    (loop while (< i n)
          do (let ((c (char-code (char string i))))
               (when (and (<= #xD800 c #xDBFF) (< (1+ i) n) (<= #xDC00 (char-code (char string (1+ i))) #xDFFF))
                 (setf c (+ #x10000 (ash (- c #xD800) 10) (- (char-code (char string (1+ i))) #xDC00)))
                 (incf i))
               (incf i)
               (cond ((< c #x80) (push c out))
                     ((< c #x800) (push (logior #xC0 (ash c -6)) out) (push (logior #x80 (logand c #x3F)) out))
                     ((< c #x10000) (push (logior #xE0 (ash c -12)) out)
                      (push (logior #x80 (logand (ash c -6) #x3F)) out) (push (logior #x80 (logand c #x3F)) out))
                     (t (push (logior #xF0 (ash c -18)) out) (push (logior #x80 (logand (ash c -12) #x3F)) out)
                        (push (logior #x80 (logand (ash c -6) #x3F)) out) (push (logior #x80 (logand c #x3F)) out)))))
    (nreverse out)))

(defun %frl-lines-file (lines &key (final-newline t))
  (let ((path (%frl-path "lines")) (octets '()))
    (loop for (l . more) on lines
          do (setf octets (append octets (%frl-utf8-octets l)))
             (when (or more final-newline) (setf octets (append octets (list 10)))))
    (%frl-write-octets path octets)))

(defun %frl-read-all (path)
  (with-open-file (s path :external-format :utf-8)
    (loop for (l missing) = (multiple-value-list (read-line s nil nil))
          while l collect (list l missing))))

(defvar *frl-cafe* (%str "caf" #xe9))
(defvar *frl-kinds*
  (list "" "plain ascii" (%str "caf" #xe9 " cr" #xe8 "me") (%str #x3042)
        (%str #x65e5 #x672c #x8a9e " " #x3068 " ascii")
        (%str #xD83D #xDE00 "a" #xDBFF #xDFFF)
        (string #\Return) "ends with cr" (%str "tab" 9 "inside")))

(deftest file-read-line-utf8.line-kinds
  (let* ((lines (append *frl-kinds* (reverse *frl-kinds*)))
         (path (%frl-lines-file lines))
         (got (%frl-read-all path)))
    (delete-file path)
    (list (equal (mapcar #'first got) lines) (every (lambda (x) (null (second x))) got) (length got)))
  (t t 18))

(deftest file-read-line-utf8.no-final-newline-and-empty-file
  (let* ((a (%frl-lines-file (list "one" *frl-cafe*) :final-newline nil))
         (b (%frl-write-octets (%frl-path "empty") '()))
         (c (%frl-write-octets (%frl-path "nl") '(10 10)))
         (r (list (%frl-read-all a) (%frl-read-all b) (%frl-read-all c))))
    (mapc #'delete-file (list a b c))
    (equal r (list (list (list "one" nil) (list *frl-cafe* t)) nil (list (list "" nil) (list "" nil)))))
  t)

(deftest file-read-line-utf8.byte-order-mark
  (let* ((path (%frl-write-octets
                (%frl-path "bom")
                (append '(#xEF #xBB #xBF) (%frl-utf8-octets (format nil "ab~%c~a~%" (code-char #xe9))))))
         (r (with-open-file (s path :external-format :utf-8)
              (list (read-line s) (read-line s)))))
    (delete-file path)
    (equal (mapcar (lambda (l) (remove (code-char #xFEFF) l)) r) (list "ab" (%str "c" #xe9))))
  t)

;; Lines of every length around the reader's 4096-byte buffer, with a multi-byte character placed so that it
;; begins before, at and after a buffer boundary.
(deftest file-read-line-utf8.buffer-boundaries
  (let ((ok t) (count 0))
    (dolist (lead '(4090 4091 4092 4093 4094 4095 4096 4097 4098))
      (dolist (mb (list (%str #xe9) (%str #x3042) (%str #xD83D #xDE00)))
        (let* ((l1 (concatenate 'string (make-string lead :initial-element #\x) mb "tail"))
               (lines (list l1 (concatenate 'string mb mb) "short"
                            (concatenate 'string (make-string 9000 :initial-element #\z) mb) l1))
               (path (%frl-lines-file lines))
               (got (mapcar #'first (%frl-read-all path))))
          (incf count)
          (unless (equal got lines) (setf ok nil))
          (delete-file path))))
    (list ok count))
  (t 27))

(defun %frl-utf8-length (string)
  (length (%frl-utf8-octets string)))

(deftest file-read-line-utf8.file-position-follows
  (let* ((lines (list "ascii" *frl-cafe* "" (%str #x3042) (make-string 5000 :initial-element #\z)
                      (%str #xD83D #xDE00 "a") "end"))
         (path (%frl-lines-file lines)) (pos 0) (ok t))
    (with-open-file (s path :external-format :utf-8)
      (dolist (l lines)
        (let ((got (read-line s)))
          (incf pos (+ (%frl-utf8-length l) 1))
          (unless (and (string= got l) (= (file-position s) pos)) (setf ok nil)))))
    (delete-file path)
    ok)
  t)

(deftest file-read-line-utf8.mixed-with-other-reads
  (let* ((cafe-two (%str "caf" #xe9 " two"))
         (kana-four (%str #x3042 #x3044 " four"))
         (path (%frl-lines-file (list "first line" cafe-two "third" kana-four "fifth")))
         (r (with-open-file (s path :external-format :utf-8)
              (list (read-char s) (peek-char nil s) (read-line s)           ; the rest of the first line
                    (progn (unread-char #\Z s) (read-line s))               ; an unread character joins the next line
                    (let ((buf (make-string 3))) (read-sequence buf s) buf) ; three characters of line three
                    (read-line s)                                           ; the rest of it
                    (progn (file-position s 0) (read-line s))               ; back to the start
                    (progn (file-position s (+ (length "first line") 1)) (read-line s))
                    (read-line s nil :eof) (read-line s) (read-line s nil :eof)))))
    (delete-file path)
    (equal r (list #\f #\i "irst line" (concatenate 'string "Z" cafe-two) "thi" "rd" "first line" cafe-two
                   "third" kana-four "fifth")))
  t)

;; A line that is not well-formed UTF-8 is read by the decoder, which substitutes; the lines around it are not
;; affected.
(deftest file-read-line-utf8.invalid-bytes
  (let* ((path (%frl-write-octets (%frl-path "bad")
                                  (append (%frl-utf8-octets (format nil "ok~%")) (list 97 #xFF 98 10 #xC3 10)
                                          (%frl-utf8-octets (format nil "after~%")))))
         (lines (mapcar #'first (%frl-read-all path))))
    (delete-file path)
    (list (first lines) (length lines) (length (second lines)) (char (second lines) 0) (char (second lines) 2)
          (car (last lines))))
  ("ok" 4 3 #\a #\b "after"))

;; The line end is LF: a CR is a character of the line, and a lone CR is no line end.
(deftest file-read-line-utf8.line-ends
  (let* ((path (%frl-write-octets (%frl-path "crlf")
                                  (list 97 13 10 98 13 99 10 13 10 100)))
         (r (mapcar (lambda (x) (map 'list #'char-code (first x))) (%frl-read-all path))))
    (delete-file path)
    r)
  ((97 13) (98 13 99) (13) (100)))
