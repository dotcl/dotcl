;;; WRITE-STRING, WRITE-LINE and WRITE-CHAR to an open string output stream, with no pretty-printer block
;;; open, write straight into the stream's own writer: no stream-type switch, no guard for the I/O errors
;;; a file or a socket can raise. The text, the line-start state (FRESH-LINE, ~&), the errors and the
;;; streams that are not plain are the same as through the general path. The counter reads how often the
;;; plain path was taken.

(defun %ssp-plain () (dotnet:static "DotCL.Runtime" "PlainStringStreamWrites"))

(deftest string-stream-plain-writes.text
  (list (with-output-to-string (s) (write-string "abc" s) (write-char #\d s) (write-line "ef" s) (write-string "gh" s))
        (with-output-to-string (s) (write-string "abcdef" s :start 2) (write-string "abcdef" s :end 2)
          (write-string "abcdef" s :start 1 :end 3) (write-string "abcdef" s :start 6) (write-string "abcdef" s :start 0 :end 0))
        (let ((s (make-string-output-stream))) (write-string "one" s) (let ((a (get-output-stream-string s))) (write-string "two" s) (list a (get-output-stream-string s))))
        (with-output-to-string (s) (write-string "" s) (write-line "" s) (write-char #\Newline s))
        (with-output-to-string (s) (write-string (coerce '(#\a #\b) 'string) s) (write-string (make-array 3 :element-type 'character :initial-contents "xyz" :adjustable t :fill-pointer 2) s)))
  ("abcdef
gh" "cdefabbc" ("one" "two") "

" "abxy"))

(deftest string-stream-plain-writes.line-start-state
  (list (with-output-to-string (s) (write-string "abc" s) (fresh-line s) (write-string "d" s))
        (with-output-to-string (s) (write-string "abc
" s) (fresh-line s) (write-string "d" s))
        (with-output-to-string (s) (write-char #\a s) (write-char #\Newline s) (fresh-line s) (write-string "x" s))
        (with-output-to-string (s) (write-line "abc" s) (fresh-line s) (write-string "d" s))
        (with-output-to-string (s) (write-string "abc
def" s :start 0 :end 4) (fresh-line s) (write-string "d" s))
        (with-output-to-string (s) (write-string "abc" s) (format s "~&x")))
  ("abc
d" "abc
d" "a
x" "abc
d" "abc
d" "abc
x"))

(deftest string-stream-plain-writes.errors
  (list (handler-case (with-output-to-string (s) (write-string "abc" s :start 4)) (error () :error))
        (handler-case (with-output-to-string (s) (write-string "abc" s :end 4)) (error () :error))
        (handler-case (with-output-to-string (s) (write-string "abc" s :start 2 :end 1)) (error () :error))
        (handler-case (with-output-to-string (s) (write-string "abc" s :start -1)) (error () :error))
        (handler-case (with-output-to-string (s) (write-string 5 s)) (error () :error))
        (handler-case (let ((s (make-string-output-stream))) (close s) (write-string "a" s)) (error () :closed))
        (handler-case (let ((s (make-string-output-stream))) (close s) (write-char #\a s)) (error () :closed)))
  (:error :error :error :error :error :closed :closed))

(deftest string-stream-plain-writes.other-streams
  (list (let ((s (make-string-output-stream :element-type 'base-char))) (write-string "abc" s) (get-output-stream-string s))
        (handler-case (let ((s (make-string-output-stream :element-type 'base-char))) (write-char (code-char 955) s) :wrote) (error () :error))
        (let ((v (make-array 0 :element-type 'character :adjustable t :fill-pointer 0)))
          (with-output-to-string (s v) (write-string "abc" s) (write-char #\d s)) v)
        (with-output-to-string (s) (let ((*standard-output* s)) (write-string "xyz")))
        (with-output-to-string (s) (let ((b (make-broadcast-stream s))) (write-string "bc" b) (write-char #\! b)))
        (with-output-to-string (s) (pprint-logical-block (s nil :prefix "[" :suffix "]") (write-string "ab" s) (pprint-newline :linear s) (write-char #\c s))))
  ("abc" :error "abcd" "xyz" "bc!" "[abc]"))

(deftest string-stream-plain-writes.threads
  (let ((ts (loop repeat 4 collect (dotcl:make-thread (lambda () (let ((n 0)) (dotimes (i 2000) (incf n (length (with-output-to-string (s) (write-string "ab" s) (write-char #\c s))))) n))))))
    (mapcar #'dotcl-internal::%thread-join ts))
  (6000 6000 6000 6000))

;; the plain path is taken for the calls of a loop: WRITE-STRING and WRITE-LINE through the plain writer (300), and
;; WRITE-CHAR straight to the stream's builder (100, counted on the stream)
(deftest-compiled-only string-stream-plain-writes.counted
  (let ((s (make-string-output-stream)) (p0 (%ssp-plain)))
    (dotimes (i 100) (write-string "abc" s) (write-char #\d s) (write-line "e" s) (write-string "abcdef" s :start 1 :end 3))
    (let ((direct (dotcl:stream-direct-char-writes s)))
      (get-output-stream-string s)
      (list (- (%ssp-plain) p0) direct)))
  (300 100))
