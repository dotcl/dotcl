;;; PEEK-CHAR T on a string input stream skips the whitespace of the current readtable on the direct
;;; path and answers the next character; end of input, a closed stream, an unread character and another
;;; readtable keep the answers of the long way.

(defun pcs-hits () (dotnet:static "DotCL.Runtime" "PeekCharSkipHits"))

(defmacro pcs (string &rest forms)
  `(with-input-from-string (s ,string) (let ((h0 (pcs-hits))) (list (list ,@forms) (- (pcs-hits) h0)))))

(deftest peek-skip.basic
  (list (pcs "   a" (peek-char t s) (read-char s))
        (pcs "a" (peek-char t s) (peek-char t s) (read-char s))
        (pcs (format nil "~C~C~C~C x" #\Tab #\Newline #\Return #\Page) (peek-char t s) (read-char s))
        (pcs "ab" (peek-char t s) (read-char s) (peek-char t s)))
  (((#\a #\a) 1) ((#\a #\a #\a) 2) ((#\x #\x) 1) ((#\a #\a #\b) 2)))

(deftest peek-skip.end-and-eof
  (list (with-input-from-string (s "") (peek-char t s nil :eof))
        (with-input-from-string (s "   ") (peek-char t s nil :eof))
        (with-input-from-string (s "   ") (handler-case (peek-char t s) (end-of-file () :eof-error)))
        (with-input-from-string (s "  ") (peek-char t s nil :eof) (read-char s nil :after))
        (with-input-from-string (s " a") (peek-char t s) (list (file-position s) (read-char s) (file-position s))))
  (:eof :eof :eof-error :after (1 #\a 2)))

(deftest peek-skip.unread
  (list (pcs "ab" (let ((c (read-char s))) (unread-char c s) (peek-char t s)) (read-char s) (read-char s))
        (pcs " b" (let ((c (read-char s))) (unread-char c s) (peek-char t s)) (read-char s))
        (pcs "  " (let ((c (read-char s))) (unread-char c s) (peek-char t s nil :eof))))
  (((#\a #\a #\b) 1) ((#\b #\b) 1) ((:eof) 0)))

(deftest peek-skip.readtable
  (let ((rt (copy-readtable nil)))
    (set-syntax-from-char #\x #\Space rt)
    (list (let ((*readtable* rt)) (pcs "xx a" (peek-char t s)))
          (let ((*readtable* rt)) (pcs "xx a" (peek-char nil s)))
          (pcs "xx a" (peek-char t s))))
  (((#\a) 1) ((#\x) 0) ((#\x) 1)))

(deftest peek-skip.closed-and-other-types
  (list (let ((s (make-string-input-stream "  a"))) (close s) (handler-case (peek-char t s) (error () :error)))
        (pcs " ab" (peek-char #\b s) (read-char s))
        (pcs "  a" (peek-char nil s) (read-char s)))
  (:error ((#\b #\b) 0) ((#\Space #\Space) 0)))
