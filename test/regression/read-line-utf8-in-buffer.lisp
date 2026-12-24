;;; READ-LINE on a UTF-8 character file takes a line that lies in the byte buffer straight from the bytes,
;;; non-ASCII text included, and gives the characters the character-at-a-time reader gives.

(defvar *rlu-file* (format nil "~a/dotcl-rlu-~d.txt" (or (dotnet:static "System.IO.Path" "GetTempPath") "/tmp")
                           (random 1000000)))

(defun %rlu-write (bytes)
  (with-open-file (o *rlu-file* :direction :output :if-exists :supersede :element-type '(unsigned-byte 8))
    (write-sequence (coerce bytes '(vector (unsigned-byte 8))) o)))

(defun %rlu-utf8 (string)
  (coerce (dotnet:invoke (dotnet:static "System.Text.Encoding" "get_UTF8") "GetBytes" string) 'list))

(defun %rlu-lines-by-read-line ()
  (with-open-file (in *rlu-file* :external-format :utf-8)
    (loop for (line missing) = (multiple-value-list (read-line in nil nil)) while line collect (list line missing))))

(defun %rlu-lines-by-read-char ()
  (with-open-file (in *rlu-file* :external-format :utf-8)
    (let ((out '()))
      (loop (let ((chars '()) (got nil) (nl nil))
              (loop (let ((c (read-char in nil nil)))
                      (cond ((null c) (return))
                            (t (setf got t) (if (char= c #\Newline) (progn (setf nl t) (return)) (push c chars))))))
              (unless got (return))
              (push (list (coerce (nreverse chars) 'string) (not nl)) out)))
      (nreverse out))))

(defun %rlu-same (bytes)
  (%rlu-write bytes)
  (equal (%rlu-lines-by-read-line) (%rlu-lines-by-read-char)))

;; Non-ASCII text is built from code points, so this file holds only ASCII.
(defun %rlu-cjk (n &optional (start #x3042))
  (coerce (loop for i below n collect (code-char (+ start i))) 'string))

(defparameter *rlu-cases*
  (list '() '(10) '(10 10 10) (%rlu-utf8 "abc") (%rlu-utf8 (format nil "abc~%")) (%rlu-utf8 (format nil "a~%~%b"))
        (%rlu-utf8 (format nil "~a~%~a~%x~%" (%rlu-cjk 13) (%rlu-cjk 5 #x30a2)))
        (%rlu-utf8 (format nil "~a~c~%next~%" (%rlu-cjk 3 #x65e5) #\Return))
        (append (%rlu-utf8 (format nil "emoji ")) '(#xf0 #x9f #x98 #x80) (%rlu-utf8 (format nil " end~%")))
        (append '(#xef #xbb #xbf) (%rlu-utf8 (format nil "bom~%line2~%")))
        (append (%rlu-utf8 "x") '(#xef #xbb #xbf) (%rlu-utf8 (format nil "y~%")))
        '(#xc3 #x28 10 97 10) '(#xe3 #x81 10 98 10) '(#x80 10) '(#xff 10 99) '(#xed #xa0 #x80 10 100 10)
        '(#xc0 #x80 10) '(#xf5 #x80 #x80 #x80 10) '(#xf4 #x90 #x80 #x80 10) '(#xe0 #x80 #x80 10) '(97 #xe3 #x81)
        '(#xe3 #x81 #x82 #xe3) (%rlu-utf8 (format nil "~a~%" (make-string 20000 :initial-element (code-char #x3042))))
        (append (loop repeat 4090 collect 97) (%rlu-utf8 (format nil "~a~%tail~%" (%rlu-cjk 5))))
        (append (loop repeat 4094 collect 97) (%rlu-utf8 (format nil "~a~%tail~%" (%rlu-cjk 1))))
        (append (loop repeat 4095 collect 97) (%rlu-utf8 (format nil "~a~%tail~%" (%rlu-cjk 1))))))

(deftest read-line-utf8-in-buffer.same-as-read-char
  (unwind-protect (every #'%rlu-same *rlu-cases*) (ignore-errors (delete-file *rlu-file*)))
  t)

(deftest read-line-utf8-in-buffer.values
  (unwind-protect
       (progn (%rlu-write (%rlu-utf8 (format nil "~a~%~%abc" (%rlu-cjk 2 #x65e5))))
              (%rlu-lines-by-read-line))
    (ignore-errors (delete-file *rlu-file*)))
  ((#.(coerce (list (code-char #x65e5) (code-char #x65e6)) 'string) nil) ("" nil) ("abc" t)))

(defun %rlu-char-path-count () (dotnet:static "DotCL.Runtime" "ReadLineCharPathCount"))

(deftest-compiled-only read-line-utf8-in-buffer.takes-lines-from-the-buffer
  (unwind-protect
       (progn
         (%rlu-write (%rlu-utf8 (with-output-to-string (s)
                                  (dotimes (i 400) (format s "~a ~d~%" (%rlu-cjk 13) i)))))
         (let ((before (%rlu-char-path-count)))
           (with-open-file (in *rlu-file* :external-format :utf-8)
             (loop while (read-line in nil nil)))
           ;; one line in a buffer refill straddles the buffer end: at most about 10 of 400 lines
           (< (- (%rlu-char-path-count) before) 20)))
    (ignore-errors (delete-file *rlu-file*)))
  t)
