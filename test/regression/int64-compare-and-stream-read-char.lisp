;;; An int64 local compared against a call form: the int64 goes to the comparison raw, so a limit above
;;; the small-integer caches is not boxed into a fresh Fixnum for every comparison. jzon reading a string
;;; from a stream compared (fill-pointer acc) with its max-string-length (1048576) for every character:
;;; 24 bytes a character, 80 MB over a 5 MB document. Below it, READ-CHAR / PEEK-CHAR / UNREAD-CHAR /
;;; FILE-POSITION on a character file stream, at the boundaries a decoder gets wrong.

(defun i64c-bytes () (dotnet:static "System.GC" "GetAllocatedBytesForCurrentThread"))

(defmacro i64c-allocation (n form)
  `(min-allocated-bytes-logged (lambda () (dotimes (i ,n) ,form))))

(defvar *i64c-acc* (make-array 16 :element-type 'character :adjustable t :fill-pointer 0))

(defun i64c-eq (acc max n)
  (declare (type (and string (not simple-string)) acc) (type (integer 1 (2147483647)) max) (fixnum n))
  (dotimes (i n) (when (= (fill-pointer acc) max) (error "equal"))))
(defun i64c-eq-first (acc max n)
  (declare (type (and string (not simple-string)) acc) (type (integer 1 (2147483647)) max) (fixnum n))
  (dotimes (i n) (when (= max (fill-pointer acc)) (error "equal"))))
(defun i64c-lt (acc max n)
  (declare (type (and string (not simple-string)) acc) (type (integer 1 (2147483647)) max) (fixnum n))
  (dotimes (i n) (unless (< (fill-pointer acc) max) (error "not less"))))
(defun i64c-ge (acc max n)
  (declare (type (and string (not simple-string)) acc) (type (integer 1 (2147483647)) max) (fixnum n))
  (dotimes (i n) (when (>= (fill-pointer acc) max) (error "ge"))))

(deftest-compiled-only int64-compare.limit-above-the-fixnum-cache-allocates-nothing
  (let ((acc *i64c-acc*))
    (i64c-eq acc 1048576 10) (i64c-eq-first acc 1048576 10) (i64c-lt acc 1048576 10) (i64c-ge acc 1048576 10)
    (list (< (i64c-allocation 1 (i64c-eq acc 1048576 100000)) 20000)
          (< (i64c-allocation 1 (i64c-eq-first acc 1048576 100000)) 20000)
          (< (i64c-allocation 1 (i64c-lt acc 1048576 100000)) 20000)
          (< (i64c-allocation 1 (i64c-ge acc 1048576 100000)) 20000)))
  (t t t t))

(defun i64c-cmp (x max)
  (declare (type (integer 1 (2147483647)) max))
  (list (= (car x) max) (< (car x) max) (> (car x) max) (<= (car x) max) (>= (car x) max)
        (= max (car x)) (< max (car x))))

(deftest int64-compare.other-operand-of-any-number-type
  (list (i64c-cmp (list 1048576) 1048576)
        (i64c-cmp (list 1048576.0d0) 1048576)
        (i64c-cmp (list 2097153/2) 1048576)
        (i64c-cmp (list (expt 10 30)) 1048576)
        (i64c-cmp (list -3) 1048576)
        (handler-case (i64c-cmp (list "x") 1048576) (type-error () :type-error)))
  ((t nil nil t t t nil)
   (t nil nil t t t nil)
   (nil nil t nil t nil t)
   (nil nil t nil t nil t)
   (nil t nil t nil nil nil)
   :type-error))

(defun i64c-order (max)
  (declare (type (integer 1 (2147483647)) max))
  ;; the call form changes MAX: the left operand is read first
  (list (< max (progn (setq max 2000000) 1500000))
        (< (progn (setq max 3000000) 2500000) max)))

(deftest int64-compare.operand-with-a-side-effect-and-a-try-block
  (list (i64c-order 1000000)
        (let ((max 1048576)) (declare (type (integer 1 (2147483647)) max))
          (list (= (handler-case (error "x") (error () 1048576)) max)
                (< (handler-case (car '(7)) (error () 0)) max)
                (> (catch 'x (throw 'x 2000000)) max))))
  ((t t) (t t t)))

;;; ---- READ-CHAR and friends on a character file stream ----

(defvar *i64c-n* 0)

(defun i64c-write (bytes)
  (let ((p (format nil "~A/i64c-~D-~D.bin" (or (uiop-free-tmp) ".") (incf *i64c-n*) (random 1000000))))
    (with-open-file (o p :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede)
      (write-sequence (coerce bytes '(vector (unsigned-byte 8))) o))
    p))

(defun uiop-free-tmp ()
  (or (ignore-errors (let ((d (dotnet:static "System.IO.Path" "GetTempPath"))) (string-right-trim "/\\" d))) "."))

(defun i64c-codes (bytes &key (format :utf-8))
  (let ((p (i64c-write bytes)))
    (unwind-protect
         (with-open-file (s p :external-format format)
           (loop for c = (read-char s nil) while c collect (char-code c)))
      (delete-file p))))

(deftest stream-read-char.empty-bom-and-utf8-lengths
  (list (i64c-codes '())
        (i64c-codes '(#xEF #xBB #xBF 65))
        (i64c-codes '(65 #xC3 #xA9 #xE6 #x97 #xA5 66))
        (i64c-codes '(13 10 65 13 10 10)))
  (nil (65279 65) (65 233 26085 66) (13 10 65 13 10 10)))

(deftest stream-read-char.four-byte-character-is-a-surrogate-pair
  (i64c-codes '(65 #xF0 #x9F #x98 #x80 66))
  (65 55357 56832 66))

(deftest stream-read-char.character-across-the-buffer-boundary
  ;; a 3-byte character starting at every offset around the common buffer sizes
  (let ((bad nil))
    (dolist (edge '(1024 4096 8192 65536))
      (loop for off from (- edge 3) to (+ edge 1)
            do (let ((codes (i64c-codes (append (make-list off :initial-element 65)
                                                '(#xE6 #x97 #xA5)
                                                (make-list 5 :initial-element 66)))))
                 (unless (and (= (length codes) (+ off 6))
                              (= (nth off codes) 26085)
                              (every (lambda (c) (= c 66)) (nthcdr (1+ off) codes)))
                   (push (list edge off) bad)))))
    bad)
  nil)

(deftest stream-read-char.huge-single-line
  (let* ((n 300000)
         (p (i64c-write (append (make-list n :initial-element 97) '(10)))))
    (unwind-protect
         (with-open-file (s p :external-format :utf-8)
           (let ((line (read-line s nil)))
             (list (length line) (read-char s nil :eof))))
      (delete-file p)))
  (300000 :eof))

(deftest stream-read-char.peek-unread-and-file-position
  (let ((p (i64c-write '(65 #xC3 #xA9 #xE6 #x97 #xA5 66))))
    (unwind-protect
         (with-open-file (s p :external-format :utf-8)
           (let ((r '()))
             (push (file-position s) r)
             (push (char-code (peek-char nil s)) r)
             (push (file-position s) r)
             (push (char-code (read-char s)) r)
             (push (file-position s) r)
             (let ((c (read-char s))) (push (char-code c) r) (push (file-position s) r)
               (unread-char c s) (push (file-position s) r) (push (char-code (read-char s)) r))
             (push (char-code (read-char s)) r)
             (push (file-position s) r)
             (file-position s 1)
             (push (list (file-position s) (char-code (read-char s)) (file-position s)) r)
             (push (list (progn (file-position s 0) (file-position s)) (char-code (read-char s)) (file-position s)) r)
             (file-position s 6)
             (push (list (char-code (read-char s)) (file-position s) (read-char s nil :eof) (file-position s)) r)
             (nreverse r)))
      (delete-file p)))
  (0 65 0 65 1 233 3 1 233 26085 6 (1 233 3) (0 65 1) (66 7 :eof 7)))
