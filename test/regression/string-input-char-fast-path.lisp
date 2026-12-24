;;; READ-CHAR and PEEK-CHAR on a string input stream: end of input, :eof-error-p and eof-value,
;;; peek types, :start / :end, UNREAD-CHAR, file positions, non-ASCII characters and bad arguments
;;; answer as they do in SBCL, whichever path (the direct one for an open stream with nothing
;;; unread, or the general one) answers.

(defun %sic-try (f)
  (handler-case (multiple-value-list (funcall f))
    (end-of-file () :eof-error)
    (error () :error)))
(defmacro %sic-tr (form) `(%sic-try (lambda () ,form)))

(deftest string-input-char-fast-path.shapes
  (let ((*print-pretty* nil))
    (prin1-to-string
     (list
    (with-input-from-string (s "abc") (list (peek-char nil s) (read-char s) (peek-char nil s) (read-char s) (read-char s) (%sic-tr (peek-char nil s)) (%sic-tr (read-char s))))
    (with-input-from-string (s "abc") (list (read-char s) (read-char s) (read-char s) (read-char s nil :eof) (read-char s nil nil) (peek-char nil s nil :eof) (peek-char nil s nil nil)))
    (with-input-from-string (s "") (list (read-char s nil :eof) (peek-char nil s nil :eof) (%sic-tr (read-char s)) (%sic-tr (peek-char nil s)) (%sic-tr (read-char s t)) (%sic-tr (peek-char nil s t :x))))
    (with-input-from-string (s "abcdef" :start 2 :end 5) (list (read-char s) (peek-char nil s) (read-char s) (read-char s) (read-char s nil :eof)))
    (with-input-from-string (s "abcdef" :start 4) (list (read-char s) (read-char s) (read-char s nil :eof)))
    (with-input-from-string (s "abcdef" :end 0) (list (read-char s nil :eof) (peek-char nil s nil :eof)))
    (with-input-from-string (s "abc") (list (read-char s) (unread-char #\a s) (peek-char nil s) (read-char s) (read-char s) (peek-char nil s)))
    (with-input-from-string (s "abc") (list (read-char s) (%sic-tr (unread-char #\z s)) (%sic-tr (unread-char #\a s)) (%sic-tr (unread-char #\a s)) (read-char s)))
    (with-input-from-string (s "  x y") (list (peek-char t s) (read-char s) (peek-char t s) (peek-char #\y s) (read-char s) (peek-char t s nil :eof) (peek-char #\q s nil :none)))
    (with-input-from-string (s "a
b
cd") (list (file-position s) (read-char s) (file-position s) (read-char s) (file-position s) (peek-char nil s) (file-position s) (read-line s) (read-line s) (file-position s) (%sic-tr (read-char s)) (file-position s)))
    (with-input-from-string (s "xyz") (list (peek-char nil s) (peek-char nil s) (file-position s) (read-char s) (file-position s) (file-position s 0) (read-char s) (file-position s)))
    (let ((s (make-string-input-stream "q1"))) (list (read-char s) (read-char s) (read-char s nil :end) (%sic-tr (read-char s))))
    (with-input-from-string (s (coerce (list #\a (code-char 955) #\b) 'string)) (list (char-code (read-char s)) (char-code (peek-char nil s)) (char-code (read-char s)) (char-code (read-char s))))
    (with-input-from-string (s "abc") (list (peek-char nil s) (listen s) (read-char s) (read-char s) (read-char s) (listen s)))
    (with-input-from-string (s "ab") (list (read-char s) (read-char-no-hang s) (%sic-tr (read-char-no-hang s)) (read-char-no-hang s nil :e)))
    (%sic-tr (read-char "abc")) (%sic-tr (peek-char nil 5))
    (with-input-from-string (s "hello") (list (read-char s) (read-line s) (%sic-tr (read-line s))))))
)
  "((#\\a #\\a #\\b #\\b #\\c :EOF-ERROR :EOF-ERROR) (#\\a #\\b #\\c :EOF NIL :EOF NIL) (:EOF :EOF :EOF-ERROR :EOF-ERROR :EOF-ERROR :EOF-ERROR) (#\\c #\\d #\\d #\\e :EOF) (#\\e #\\f :EOF) (:EOF :EOF) (#\\a NIL #\\a #\\a #\\b #\\c) (#\\a (NIL) (NIL) (NIL) #\\a) (#\\x #\\x #\\y #\\y #\\y :EOF :NONE) (0 #\\a 1 #\\Newline 2 #\\b 2 \"b\" \"cd\" 6 :EOF-ERROR 6) (#\\x #\\x 0 #\\x 1 0 #\\x 1) (#\\q #\\1 :END :EOF-ERROR) (97 955 955 98) (#\\a T #\\a #\\b #\\c NIL) (#\\a #\\b :EOF-ERROR :E) :ERROR :ERROR (#\\h \"ello\" :EOF-ERROR))")

;;; A closed string input stream refuses to be read (SBCL keeps reading it; nothing in the standard asks for either).
(deftest string-input-char-fast-path.closed-stream
  (let ((s (make-string-input-stream "ab")))
    (list (read-char s)
          (progn (close s) nil)
          (%sic-tr (read-char s))
          (%sic-tr (peek-char nil s))
          (%sic-tr (read-char s nil :eof))
          (%sic-tr (peek-char nil s nil :eof))))
  (#\a nil :error :error :error :error))
