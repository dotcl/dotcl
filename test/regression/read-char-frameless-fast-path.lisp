;;; READ-CHAR and PEEK-CHAR on a character file stream whose next byte is ASCII are answered by a method that
;;; holds that case and nothing else (no frame of its own); everything else is in a second method. The answers
;;; of both stay what they were: an unread character, a closed stream, a binary stream, a first call that
;;; works out the element type, a multi-byte character, end of file.

(defvar *rcf-n* 0)

(defun rcf-file (text)
  (let ((p (format nil "~A/rcf-~D.dat" (regression-temp-dir) (incf *rcf-n*))))
    (with-open-file (o p :direction :output :if-exists :supersede :external-format :utf-8)
      (write-string text o))
    p))

(deftest read-char-fast.sequence
  (with-open-file (s (rcf-file (concatenate 'string "ab" (string (code-char 233)) "c")) :external-format :utf-8)
    (list (peek-char nil s) (read-char s) (peek-char nil s) (read-char s) (peek-char nil s)
          (char-code (read-char s)) (read-char s) (peek-char nil s nil :eof) (read-char s nil :eof)
          (handler-case (read-char s) (end-of-file () :end-of-file))))
  (#\a #\a #\b #\b #\LATIN_SMALL_LETTER_E_WITH_ACUTE 233 #\c :eof :eof :end-of-file))

(deftest read-char-fast.unread
  (with-open-file (s (rcf-file "xyz") :external-format :utf-8)
    (let ((a (read-char s)))
      (unread-char a s)
      (list (peek-char nil s) (read-char s) (read-char s) (progn (unread-char #\y s) (peek-char nil s))
            (read-char s) (read-char s))))
  (#\x #\x #\y #\y #\y #\z))

(deftest read-char-fast.closed-and-binary
  (let ((s (open (rcf-file "abc") :external-format :utf-8)))
    (read-char s)
    (close s)
    (list (handler-case (read-char s) (error () :error))
          (handler-case (peek-char nil s) (error () :error))
          (with-open-file (b (rcf-file "abc") :element-type '(unsigned-byte 8))
            (list (handler-case (read-char b) (error () :error))
                  (handler-case (peek-char nil b) (error () :error))))))
  (:error :error (:error :error)))

(deftest read-char-fast.element-types
  (list (with-open-file (s (rcf-file "q") :element-type 'base-char :external-format :utf-8)
          (list (peek-char nil s) (read-char s)))
        (with-open-file (s (rcf-file "q") :element-type 'character :external-format :latin-1)
          (list (peek-char nil s) (read-char s))))
  ((#\q #\q) (#\q #\q)))

(deftest read-char-fast.peek-types
  (with-open-file (s (rcf-file "abc") :external-format :utf-8)
    (list (peek-char t s) (peek-char #\c s) (read-char s)))
  (#\a #\c #\c))

(defun rcf-method-exists (name)
  (let* ((ty (dotnet:static "System.Type" "GetType" "DotCL.Runtime, DotCL.Runtime"))
         (m (dotnet:invoke ty "GetMethod" name 40)))   ; BindingFlags.Static | NonPublic
    (not (null m))))

(deftest-compiled-only read-char-fast.split-into-two-methods
  (list (rcf-method-exists "ReadCharMore") (rcf-method-exists "PeekCharMore"))
  (t t))
