;;; READ-CHAR and PEEK-CHAR on a string input stream with a character put back by UNREAD-CHAR answer from the
;;; put-back character on the direct path; the long way keeps every other case (end of
;;; input, :end, file positions, peek-type).

(defun suf-hits () (dotnet:static "DotCL.Runtime" "StringUnreadFastHits"))

(deftest string-unread.read-after-unread
  (with-input-from-string (s "abc")
    (let ((h0 (suf-hits)) (c (read-char s)))
      (unread-char c s)
      (list (read-char s) (read-char s) (read-char s) (read-char s nil :eof) (- (suf-hits) h0))))
  (#\a #\b #\c :eof 1))

(deftest string-unread.peek-after-unread
  (with-input-from-string (s "xy")
    (let ((h0 (suf-hits)) (c (read-char s)))
      (unread-char c s)
      (list (peek-char nil s) (peek-char nil s) (read-char s) (peek-char nil s) (read-char s)
            (peek-char nil s nil :eof) (- (suf-hits) h0))))
  (#\x #\x #\x #\y #\y :eof 3))

(deftest string-unread.every-position
  (let ((bad nil) (str "hello world"))
    (dotimes (n (length str))
      (with-input-from-string (s str)
        (let (c)
          (dotimes (i (1+ n)) (setq c (read-char s)))
          (unread-char c s)
          (let ((h0 (suf-hits)) (pos (file-position s)))
            (unless (and (char= (peek-char nil s) c) (= (file-position s) pos)
                         (char= (read-char s) c) (= (file-position s) (1+ n))
                         (= (- (suf-hits) h0) 2))
              (push n bad))))))
    bad)
  nil)

(deftest string-unread.end-and-empty
  (list (with-input-from-string (s "") (read-char s nil :eof))
        (with-input-from-string (s "a" :end 1)
          (let ((c (read-char s))) (unread-char c s) (list (read-char s) (read-char s nil :eof))))
        (with-input-from-string (s "abcdef" :start 2 :end 4)
          (let ((c (read-char s))) (unread-char c s) (list (read-char s) (read-char s) (read-char s nil :eof)))))
  (:eof (#\a :eof) (#\c #\d :eof)))

(deftest string-unread.unusual-chars
  (list (with-input-from-string (s (string (code-char #x3042)))
          (let ((c (read-char s))) (unread-char c s) (char-code (read-char s))))
        (with-input-from-string (s (string (code-char #xFFFF)))
          (let ((c (read-char s))) (unread-char c s) (char-code (peek-char nil s)))))
  (#x3042 #xFFFF))

(deftest string-unread.peek-types-keep-long-way
  (with-input-from-string (s "  ab")
    (let ((c (read-char s)))
      (unread-char c s)
      (list (peek-char t s) (read-char s) (peek-char #\b s) (read-char s))))
  (#\a #\a #\b #\b))
