;;; READ-BYTE on an octet file stream, READ-SEQUENCE into a string and READ-LINE on a UTF-8 file: the
;;; blocks of ASCII are widened in bulk and a line is taken from the byte buffer, with the same answers as
;;; reading one element at a time, whatever falls on a buffer boundary.

(defvar *frb-n* 0)

(defun frb-path ()
  (format nil "~A/frb-~D.dat" (regression-temp-dir) (incf *frb-n*)))

(defun frb-write-octets (path octets)
  (with-open-file (o path :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede)
    (write-sequence (coerce octets '(vector (unsigned-byte 8))) o))
  path)

(defun frb-write-text (path string &optional (external-format :utf-8))
  (with-open-file (o path :direction :output :if-exists :supersede :external-format external-format)
    (write-string string o))
  path)

(defun frb-mixed (n)
  "N characters: mostly ASCII, with 2-byte and 3-byte characters and newlines spread through them."
  (let ((s (make-string n)))
    (dotimes (i n s)
      (setf (char s i)
            (cond ((zerop (mod i 997)) (code-char 233))
                  ((zerop (mod i 1999)) (code-char 20320))
                  ((zerop (mod i 61)) #\Newline)
                  (t (code-char (+ 97 (mod i 26)))))))))

(deftest file-read-byte.values-eof-and-position
  (let ((p (frb-write-octets (frb-path) '(0 1 127 128 255))))
    (with-open-file (s p :element-type '(unsigned-byte 8))
      (list (loop repeat 5 collect (read-byte s))
            (file-position s)
            (read-byte s nil :eof) (read-byte s nil 99)
            (handler-case (read-byte s) (end-of-file () :eof-error))
            (handler-case (read-byte s t) (end-of-file () :eof-error)))))
  ((0 1 127 128 255) 5 :eof 99 :eof-error :eof-error))

(deftest file-read-byte.empty-and-large
  (let ((e (frb-write-octets (frb-path) '()))
        (big (frb-write-octets (frb-path) (loop for i below 200000 collect (mod (* i 7) 256)))))
    (list (with-open-file (s e :element-type '(unsigned-byte 8)) (read-byte s nil :eof))
          (with-open-file (s big :element-type '(unsigned-byte 8))
            (let ((sum 0) (n 0))
              (loop for b = (read-byte s nil nil) while b do (incf sum b) (incf n))
              (list n sum (file-position s))))))
  (:eof (200000 25499040 200000)))

(deftest file-read-byte.other-element-types
  (let ((p (frb-write-octets (frb-path) '(1 2 3 4 255 255 0 128))))
    (list (with-open-file (s p :element-type '(unsigned-byte 16)) (list (read-byte s) (read-byte s) (read-byte s) (read-byte s)))
          (with-open-file (s p :element-type '(signed-byte 8)) (loop repeat 8 collect (read-byte s)))
          (with-open-file (s p :element-type '(unsigned-byte 8)) (list (read-byte s) (progn (file-position s 6) (read-byte s))))
          (with-open-file (s p :element-type :default) (list (read-byte s) (read-byte s)))))
  ((513 1027 65535 32768) (1 2 3 4 -1 -1 0 -128) (1 0) (1 2)))

(deftest file-read-byte.errors
  (let ((p (frb-write-octets (frb-path) '(1 2 3))) (tp (frb-write-text (frb-path) "abc")))
    (let ((closed (open p :element-type '(unsigned-byte 8))))
      (close closed)
      (list (handler-case (with-open-file (s tp) (read-byte s)) (type-error () :type-error) (error () :error))
            (handler-case (read-byte closed) (error () :error))
            (handler-case (with-open-file (s p :direction :output :if-exists :supersede :element-type '(unsigned-byte 8)) (read-byte s))
              (error () :error)))))
  (:type-error :error :error))

(deftest file-read-sequence.string-blocks-and-boundaries
  (let* ((text (frb-mixed 300000))
         (p (frb-write-text (frb-path) text)))
    (loop for block in '(1 7 1000 4095 4096 4097 65535 65536 65537 70001 300000 400000)
          always (with-open-file (s p)
                   (let ((buf (make-string block)) (out (make-string-output-stream)) (total 0))
                     (loop for n = (read-sequence buf s) while (plusp n)
                           do (write-string buf out :end n) (incf total n))
                     (and (= total 300000) (string= (get-output-stream-string out) text))))))
  t)

(deftest file-read-sequence.partial-and-positions
  (let* ((text (frb-mixed 100000)) (p (frb-write-text (frb-path) text)))
    (with-open-file (s p)
      (let ((a (make-string 5000)) (b (make-string 3000 :initial-element #\#)))
        (list (read-sequence a s) (string= a text :end2 5000)
              (read-sequence b s :start 100 :end 2100) (string= b text :start1 100 :end1 2100 :start2 5000 :end2 7000)
              (char b 99) (char b 2100)
              (file-position s)
              (read-char s)))))
  (5000 t 2100 t #\# #\# 7014 #\g))

(deftest file-read-sequence.latin-1-and-utf-16
  (let ((l (frb-write-text (frb-path) (concatenate 'string "ab" (string (code-char 233)) "cd") :latin-1))
        (u (frb-write-text (frb-path) (concatenate 'string "ab" (string (code-char 233)) "cd") :utf-16le)))
    (list (with-open-file (s l :external-format :latin-1) (let ((b (make-string 10))) (subseq b 0 (read-sequence b s))))
          (with-open-file (s u :external-format :utf-16le) (let ((b (make-string 10))) (subseq b 0 (read-sequence b s))))))
  (#.(concatenate 'string "ab" (string (code-char 233)) "cd") #.(concatenate 'string "ab" (string (code-char 233)) "cd")))

(deftest file-read-line.lengths-around-the-buffer
  (let* ((lens '(0 1 4095 4096 4097 65535 65536 65537 70000 3))
         (lines (loop for n in lens for k from 0
                      collect (let ((s (make-string n :initial-element (code-char (+ 97 (mod k 26)))))) s)))
         (text (with-output-to-string (o) (dolist (l lines) (write-string l o) (terpri o))))
         (p (frb-write-text (frb-path) text)))
    (with-open-file (s p)
      (list (loop for l = (read-line s nil nil) while l collect (length l))
            (file-position s))))
  ((0 1 4095 4096 4097 65535 65536 65537 70000 3) 278910))

(deftest file-read-line.mixed-text-and-missing-final-newline
  (let* ((text (frb-mixed 250000))
         (p (frb-write-text (frb-path) text))
         (expected (let ((r '()) (start 0))
                     (loop for nl = (position #\Newline text :start start)
                           while nl do (push (subseq text start nl) r) (setf start (1+ nl)))
                     (when (< start (length text)) (push (subseq text start) r))
                     (nreverse r))))
    (with-open-file (s p)
      (list (equal (loop for l = (read-line s nil nil) while l collect l) expected)
            (multiple-value-list (read-line s nil :eof)))))
  (t (:eof t)))

(deftest file-read-line.missing-newline-flag-and-crlf
  (let ((a (frb-write-text (frb-path) (format nil "one~%two")))
        (b (frb-write-octets (frb-path) (map 'list #'char-code (format nil "x~C~Cy~C~Cz" #\Return #\Newline #\Return #\Newline)))))
    (list (with-open-file (s a) (list (multiple-value-list (read-line s)) (multiple-value-list (read-line s)) (multiple-value-list (read-line s nil :e))))
          (with-open-file (s b) (loop for l = (read-line s nil nil) while l collect (map 'list #'char-code l)))))
  ((("one" nil) ("two" t) (:e t)) ((120 13) (121 13) (122))))

(defun frb-fast-hits () (dotnet:static "DotCL.Runtime" "ReadByteFastHits"))

(deftest-compiled-only file-read-byte.fast-path-counted
  (let ((p (frb-write-octets (frb-path) '(1 2 3 4 5))))
    (let ((h0 (frb-fast-hits)))
      (with-open-file (s p :element-type '(unsigned-byte 8)) (loop repeat 5 do (read-byte s)) (read-byte s nil nil))   ; 5 bytes and the end
      (with-open-file (s p :element-type '(unsigned-byte 16)) (read-byte s))                                              ; another width: general path
      (with-open-file (s p :element-type :default) (read-byte s))                                                         ; bivalent: general path
      (list (- (frb-fast-hits) h0))))
  (6))
