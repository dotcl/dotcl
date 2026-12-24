;;; READ-CHAR and PEEK-CHAR on a file stream reach the character through two small helpers, LispChar.Make and the
;;; stream's character-element check. Both must be inlined into the caller (they were calls of their own, about a
;;; quarter of the per-character cost), and keep answering as before.

(defun chp-flags (type-name method-name binding)
  (let* ((ty (dotnet:static "System.Type" "GetType" type-name))
         (m (if binding (dotnet:invoke ty "GetMethod" method-name binding) (dotnet:invoke ty "GetMethod" method-name))))
    (dotnet:invoke (dotnet:invoke m "GetMethodImplementationFlags") "ToString")))

(deftest-compiled-only char-hot-path.char-make-is-inlined
  (chp-flags "DotCL.LispChar, DotCL.Runtime" "Make" nil)
  "AggressiveInlining")

(deftest-compiled-only char-hot-path.character-element-check-is-inlined
  ;; BindingFlags.Instance | BindingFlags.NonPublic
  (chp-flags "DotCL.LispStream, DotCL.Runtime" "get_IsCharacterElement" 36)
  "AggressiveInlining")

(deftest char-hot-path.characters-are-shared
  (list (eq (code-char 65) (code-char 65)) (eq (code-char 127) (code-char 127)) (eq (code-char 128) (code-char 128))
        (eq (code-char 12354) (code-char 12354)) (char-code (code-char 0)) (char-code (code-char 127)))
  (t t t t 0 127))

(defvar *chp-n* 0)

(deftest char-hot-path.file-reads-and-element-types
  (let ((p (format nil "~A/chp-~D.dat" (regression-temp-dir) (incf *chp-n*))))
    (with-open-file (o p :direction :output :if-exists :supersede :external-format :utf-8)
      (write-string (concatenate 'string "ab" (string (code-char 233)) (string (code-char 12354)) "c") o))
    (list (with-open-file (s p :external-format :utf-8)
            (list (peek-char nil s) (read-char s) (read-char s) (peek-char nil s) (read-char s) (read-char s)
                  (peek-char nil s) (read-char s) (peek-char nil s nil :eof)))
          (with-open-file (s p :element-type 'base-char :external-format :latin-1) (char-code (read-char s)))
          (with-open-file (s p :element-type '(unsigned-byte 8))
            (handler-case (progn (read-char s) :no-error) (error () :error)))))
  ((#\a #\a #\b #\LATIN_SMALL_LETTER_E_WITH_ACUTE #\LATIN_SMALL_LETTER_E_WITH_ACUTE #\HIRAGANA_LETTER_A #\c #\c :eof) 97 :error))
