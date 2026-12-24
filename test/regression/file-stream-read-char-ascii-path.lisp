;;; READ-CHAR / PEEK-CHAR on a UTF-8 character file stream between characters, with an ASCII byte next in
;;; the buffer, take the plain path (one buffered byte, no pending-character machinery). The counter is the
;;; number of calls that path answered; every other case keeps its old answer and counts nothing.
(require "dotcl-gray")

(defvar *fsra-n* 0)

(defun fsra-write (bytes)
  (let ((p (format nil "~A/fsra-~D-~D.bin"
                   (string-right-trim "/\\" (dotnet:static "System.IO.Path" "GetTempPath"))
                   (incf *fsra-n*) (random 1000000))))
    (with-open-file (o p :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede)
      (write-sequence (coerce bytes '(vector (unsigned-byte 8))) o))
    p))

(defmacro fsra-with ((s bytes &rest open-args) &body body)
  `(let ((p (fsra-write ,bytes)))
     (unwind-protect (with-open-file (,s p :external-format :utf-8 ,@open-args) ,@body)
       (delete-file p))))

(defun fsra-ascii (n) (loop for i below n collect (+ 97 (mod i 26))))

(deftest file-stream-read-char-ascii-path.read-char-counts-and-values
  (fsra-with (s (fsra-ascii 10000))
    (let ((codes (loop for c = (read-char s nil) while c collect (char-code c)))
          (hits (dotcl:stream-fast-reads s)))
      (list (equal codes (fsra-ascii 10000))
            ;; all but the reads that refill the 4096-byte buffer (3 of them)
            (>= hits 9990)
            (file-position s))))
  (t t 10000))

(deftest file-stream-read-char-ascii-path.peek-and-read
  (fsra-with (s (fsra-ascii 10000))
    (let ((ok t))
      (dotimes (i 10000)
        (let ((p (peek-char nil s)) (r (read-char s)))
          (unless (and (char= p r) (= (char-code r) (nth (mod i 26) (fsra-ascii 26)))) (setq ok nil))))
      (list ok (>= (dotcl:stream-fast-reads s) 19980) (read-char s nil :eof) (peek-char nil s nil :eof))))
  (t t :eof :eof))

(deftest file-stream-read-char-ascii-path.multibyte-across-the-buffer-end
  ;; a 3-byte character starting at each offset around the 4096-byte buffer, read with peek and unread
  (let ((bad nil))
    (loop for off from 4090 to 4098
          do (fsra-with (s (append (make-list off :initial-element 65) '(#xE6 #x97 #xA5 66 67)))
               (let ((codes '()))
                 (dotimes (i off) (push (char-code (read-char s)) codes))
                 (let ((pk (peek-char nil s)))
                   (push pk codes)
                   (let ((c (read-char s)))
                     (unread-char c s)
                     (push (list (char-code c) (file-position s)) codes)
                     (read-char s)))
                 (push (list (char-code (read-char s)) (file-position s)) codes)
                 (push (read-char s nil :eof) codes)
                 (unless (and (equal (subseq codes 0 4) (list #\C (list 66 (+ off 4)) (list 26085 off) (code-char 26085)))
                              (= (length codes) (+ off 4)))
                   (push (list off (subseq codes 0 4)) bad)))))
    bad)
  nil)

(deftest file-stream-read-char-ascii-path.bom-surrogate-crlf-eof
  (list (fsra-with (s '()) (list (read-char s nil :eof) (peek-char nil s nil :eof) (dotcl:stream-fast-reads s)))
        (fsra-with (s '(#xEF #xBB #xBF 65 66))
          (list (char-code (read-char s)) (char-code (read-char s)) (char-code (read-char s)) (file-position s)))
        (fsra-with (s '(65 #xF0 #x9F #x98 #x80 66))
          (list (char-code (read-char s)) (char-code (peek-char nil s)) (char-code (read-char s))
                (file-position s) (char-code (read-char s)) (file-position s) (char-code (read-char s))))
        (fsra-with (s '(65 13 10 66))
          (list (char-code (read-char s)) (char-code (read-char s)) (char-code (read-char s))
                (char-code (read-char s)) (read-char s nil :eof))))
  ((:eof :eof 0)
   (65279 65 66 5)
   (65 55357 55357 1 56832 5 66)
   (65 13 10 66 :eof)))

(deftest file-stream-read-char-ascii-path.other-streams-are-not-taken
  (let ((p (fsra-write '(97 98 99 100))))
    (unwind-protect
         (with-open-file (in p :external-format :utf-8)
           (let* ((out (make-string-output-stream))
                  (echo (make-echo-stream in out))
                  (tw (make-two-way-stream in (make-broadcast-stream)))
                  (sis (make-string-input-stream "xy"))
                  (a (read-char echo)) (b (read-char tw)))
             (list a b (get-output-stream-string out)
                   (dotcl:stream-fast-reads in) (dotcl:stream-fast-reads echo) (dotcl:stream-fast-reads sis)
                   (read-char sis) (peek-char nil sis) (read-char sis) (read-char sis nil :eof))))
      (delete-file p)))
  (#\a #\b "a" 0 0 0 #\x #\y #\y :eof))

(defclass fsra-gray (dotcl-gray:fundamental-character-input-stream) ((chars :initarg :chars :accessor fsra-chars)))
(defmethod dotcl-gray:stream-read-char ((s fsra-gray)) (if (fsra-chars s) (pop (fsra-chars s)) :eof))
(defmethod dotcl-gray:stream-unread-char ((s fsra-gray) c) (push c (fsra-chars s)) nil)

(deftest file-stream-read-char-ascii-path.gray-stream-and-binary-and-closed
  (let ((g (make-instance 'fsra-gray :chars (list #\p #\q))))
    (list (read-char g) (read-char g) (read-char g nil :eof)
          (let ((p (fsra-write '(97))))
            (unwind-protect
                 (with-open-file (b p :element-type '(unsigned-byte 8))
                   (handler-case (read-char b) (type-error () :type-error)))
              (delete-file p)))
          (let ((p (fsra-write '(97))) (s nil))
            (unwind-protect
                 (progn (setq s (open p :external-format :utf-8)) (close s)
                        (handler-case (read-char s) (stream-error () :stream-error)))
              (delete-file p)))))
  (#\p #\q :eof :type-error :stream-error))

(deftest file-stream-read-char-ascii-path.io-stream-sees-its-own-writes
  ;; a stream with a writer on the same file does not take the plain path
  (let ((p (fsra-write '(97 98 99))))
    (unwind-protect
         (with-open-file (io p :direction :io :if-exists :overwrite :external-format :utf-8)
           (list (read-char io) (progn (write-char #\Z io) (file-position io)) (read-char io nil :eof)
                 (dotcl:stream-fast-reads io)))
      (delete-file p)))
  (#\a 2 #\c 0))
