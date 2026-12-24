;;; WRITE-CHAR to an open character string output stream appends to the stream's own builder. The text, the line
;;; position (FRESH-LINE, ~&, ~T), the element type, the clearing by GET-OUTPUT-STREAM-STRING, characters outside the
;;; Basic Multilingual Plane (two UTF-16 halves), a stream that is closed, and a pretty-printer block that is open
;;; all behave as through the general path. The counter says how often the direct path was taken.

(defun swc-count (s) (dotcl:stream-direct-char-writes s))

(deftest string-stream-write-char.text-and-return-value
  (let ((s (make-string-output-stream)))
    (list (write-char #\a s) (write-char #\Newline s) (write-char #\b s) (get-output-stream-string s)))
  (#\a #\Newline #\b "a
b"))

(deftest string-stream-write-char.line-position
  (list (with-output-to-string (s) (write-char #\a s) (fresh-line s) (write-char #\b s))
        (with-output-to-string (s) (write-char #\a s) (write-char #\Newline s) (fresh-line s) (write-char #\b s))
        (with-output-to-string (s) (fresh-line s) (write-char #\x s))
        (with-output-to-string (s) (write-char #\a s) (format s "~&b"))
        (with-output-to-string (s) (write-char #\a s) (write-char #\Newline s) (format s "~&b"))
        (with-output-to-string (s) (write-char #\a s) (write-char #\b s) (format s "~5Tc")))
  ("a
b" "a
b" "x" "a
b" "a
b" "ab   c"))

(deftest string-stream-write-char.cleared-by-get-output-stream-string
  (let ((s (make-string-output-stream)))
    (write-char #\a s) (write-char #\Newline s)
    (let ((first (get-output-stream-string s)))
      (write-char #\b s)
      (fresh-line s)
      (write-char #\c s)
      (list first (get-output-stream-string s) (get-output-stream-string s)
            (progn (fresh-line s) (write-char #\d s) (get-output-stream-string s)))))
  ("a
" "b
c" "" "d"))

(deftest string-stream-write-char.element-types
  (list (let ((s (make-string-output-stream :element-type 'base-char))) (write-char #\a s) (write-char #\b s) (get-output-stream-string s))
        (let ((s (make-string-output-stream :element-type 'character))) (write-char #\a s) (get-output-stream-string s))
        (handler-case (let ((s (make-string-output-stream :element-type 'base-char))) (write-char (code-char 955) s) (length (get-output-stream-string s)))
          (error () :error))
        (with-output-to-string (s nil :element-type 'character) (write-char #\z s)))
  ("ab" "a" :error "z"))

(deftest string-stream-write-char.non-bmp-and-high-chars
  (list (map 'list #'char-code (with-output-to-string (s) (write-char (code-char 233) s) (write-char (code-char 955) s)
                                 (write-char (code-char #xD83D) s) (write-char (code-char #xDE00) s)))
        (length (with-output-to-string (s) (dotimes (i 5000) (write-char (code-char (+ 32 (mod i 90000))) s)))))
  ((233 955 55357 56832) 5000))

(deftest string-stream-write-char.closed-and-wrong-arguments
  (let ((s (make-string-output-stream)))
    (write-char #\a s)
    (close s)
    (list (handler-case (write-char #\b s) (error () :error))
          (handler-case (write-char 65 (make-string-output-stream)) (error () :error))
          (handler-case (write-char nil (make-string-output-stream)) (error () :error))))
  (:error :error :error))

(deftest string-stream-write-char.inside-a-pretty-printer-block
  (let ((*print-pretty* t))
    (list (with-output-to-string (s)
            (pprint-logical-block (s nil :prefix "(" :suffix ")")
              (write-char #\a s) (pprint-newline :fill s) (write-char #\b s)))
          (with-output-to-string (s) (write-char #\x s) (pprint-logical-block (s nil) (write-char #\y s)) (write-char #\z s))))
  ("(ab)" "xyz"))

(deftest-compiled-only string-stream-write-char.direct-path-is-taken
  (let ((s (make-string-output-stream)) (n 0))
    (write-char #\a s)                         ; the first call works the element type out
    (let ((c0 (swc-count s)))
      (dotimes (i 100) (write-char #\b s))
      (write-string "xy" s)
      (list (- (swc-count s) c0)
            (string= (get-output-stream-string s) (concatenate 'string "a" (make-string 100 :initial-element #\b) "xy"))
            (let ((w (make-string-output-stream))) (write-char #\a w) (write-char #\b w) (write-char #\c w) (setf n (swc-count w)) n)
            (swc-count *standard-output*))))
  (100 t 2 0))
