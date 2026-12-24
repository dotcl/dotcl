;;; READ-CHAR on a UTF-8 file stream decodes two- and three-byte sequences in the reader's fast path, and
;;; builds the character through a table lookup that is inlined there. The sequences at the edges of what is
;;; well formed (and just outside it) read as they did through the decoder, with the same FILE-POSITION.

(defvar *fmi-n* 0)

(defun fmi-trace (bytes)
  (let ((p (format nil "~A/fmi-~D.dat" (regression-temp-dir) (incf *fmi-n*))))
    (with-open-file (o p :direction :output :if-exists :supersede :element-type '(unsigned-byte 8))
      (write-sequence (coerce bytes '(vector (unsigned-byte 8))) o))
    (with-open-file (s p :external-format :utf-8)
      (loop for c = (read-char s nil nil) while c collect (list (char-code c) (file-position s))))))

(deftest file-multibyte-inline.two-byte-edges
  (list (fmi-trace '(194 128))        ; U+0080, the lowest
        (fmi-trace '(223 191))        ; U+07FF, the highest
        (fmi-trace '(193 128))        ; overlong lead
        (fmi-trace '(194 127))        ; not a continuation
        (fmi-trace '(194 192))
        (fmi-trace '(194)))           ; cut off
  (((128 2)) ((2047 2)) ((65533 1) (65533 2)) ((65533 0) (127 2)) ((65533 0) (65533 2)) ((65533 0))))

(deftest file-multibyte-inline.three-byte-edges
  (list (fmi-trace '(224 160 128))    ; U+0800, the lowest
        (fmi-trace '(224 159 191))    ; overlong
        (fmi-trace '(237 159 191))    ; U+D7FF, below the surrogates
        (fmi-trace '(237 160 128))    ; a surrogate
        (fmi-trace '(238 128 128))    ; U+E000
        (fmi-trace '(239 191 191))    ; U+FFFF
        (fmi-trace '(225 128 127))    ; bad third byte
        (fmi-trace '(225 127 128))    ; bad second byte
        (fmi-trace '(225 128)))       ; cut off
  (((2048 3)) ((65533 0) (65533 2) (65533 3)) ((55295 3)) ((65533 0) (65533 2) (65533 3))
   ((57344 3)) ((65535 3)) ((65533 0) (127 3)) ((65533 0) (127 2) (65533 3)) ((65533 0))))

(deftest file-multibyte-inline.mixed-run
  (fmi-trace '(97 195 169 227 129 130 98 224 160 128 240 159 152 128 99))
  ((97 1) (233 3) (12354 6) (98 7) (2048 10) (55357 10) (56832 14) (99 15)))

(defun fmi-flags ()
  (let* ((ty (dotnet:static "System.Type" "GetType" "DotCL.LispChar, DotCL.Runtime"))
         (m (dotnet:invoke ty "GetMethod" "MakeHot")))
    (dotnet:invoke (dotnet:invoke m "GetMethodImplementationFlags") "ToString")))

(deftest-compiled-only file-multibyte-inline.table-lookup-is-inlined
  (fmi-flags)
  "AggressiveInlining")
