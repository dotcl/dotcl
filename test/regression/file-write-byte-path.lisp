;;; WRITE-BYTE of an octet to a binary file stream of octets goes straight to the byte stream; every other
;;; case (another element width, a value out of range, a stream that also takes characters, a closed or
;;; non-binary stream) keeps its old answer.

(defvar *fwb-n* 0)

(defun fwb-path () (format nil "~A/fwb-~D.dat" (regression-temp-dir) (incf *fwb-n*)))

(defun fwb-read-all (path)
  (with-open-file (s path :element-type '(unsigned-byte 8))
    (let ((v (make-array (file-length s) :element-type '(unsigned-byte 8))))
      (read-sequence v s)
      (coerce v 'list))))

(defun fwb-hits () (dotnet:static "DotCL.Runtime" "WriteByteFastHits"))

(deftest file-write-byte.values-and-return
  (let ((p (fwb-path)))
    (list (with-open-file (o p :direction :output :if-exists :supersede :element-type '(unsigned-byte 8))
            (list (write-byte 0 o) (write-byte 255 o) (write-byte 65 o) (file-position o)
                  (progn (dotimes (i 1000) (write-byte (mod i 256) o)) (file-position o))))
          (length (fwb-read-all p))
          (subseq (fwb-read-all p) 0 5)))
  ((0 255 65 3 1003) 1003 (0 255 65 0 1)))

(deftest file-write-byte.errors
  (let ((p (fwb-path)))
    (with-open-file (o p :direction :output :if-exists :supersede :element-type '(unsigned-byte 8))
      (list (handler-case (write-byte 256 o) (error () :error))
            (handler-case (write-byte -1 o) (error () :error))
            (handler-case (write-byte 1.5 o) (error () :error))
            (handler-case (write-byte nil o) (error () :error))
            (handler-case (write-byte (expt 10 30) o) (error () :error))
            (progn (write-byte 7 o) (file-position o)))))
  (:error :error :error :error :error 1))

(deftest file-write-byte.other-kinds-of-stream
  (let ((p (fwb-path)) (cp (fwb-path)))
    (list (with-open-file (o p :direction :output :if-exists :supersede :element-type '(unsigned-byte 16))
            (write-byte 513 o) (write-byte 65535 o) (file-position o))
          (fwb-read-all p)
          (with-open-file (o p :direction :output :if-exists :supersede :element-type '(signed-byte 8))
            (write-byte -1 o) (write-byte -128 o) (write-byte 127 o))
          (fwb-read-all p)
          (with-open-file (o cp :direction :output :if-exists :supersede)
            (handler-case (write-byte 65 o) (type-error () :type-error) (error () :error)))
          (with-open-file (o p :direction :output :if-exists :supersede :element-type :default)
            (write-char #\a o) (write-byte 66 o) (write-char #\c o) (write-byte 255 o))
          (fwb-read-all p)))
  (2 (1 2 255 255) 127 (255 128 127) :type-error 255 (97 66 99 255)))

(deftest file-write-byte.closed-and-input-streams
  (let ((p (fwb-path)))
    (with-open-file (o p :direction :output :if-exists :supersede :element-type '(unsigned-byte 8)) (write-byte 1 o))
    (let ((closed (open p :direction :output :if-exists :supersede :element-type '(unsigned-byte 8))))
      (close closed)
      (list (handler-case (write-byte 1 closed) (error () :error))
            (with-open-file (i p :element-type '(unsigned-byte 8)) (handler-case (write-byte 1 i) (error () :error)))
            (handler-case (write-byte 1 'not-a-stream) (error () :error)))))
  (:error :error :error))

(deftest file-write-byte.append-and-io
  (let ((p (fwb-path)))
    (with-open-file (o p :direction :output :if-exists :supersede :element-type '(unsigned-byte 8)) (write-byte 1 o) (write-byte 2 o))
    (with-open-file (o p :direction :output :if-exists :append :element-type '(unsigned-byte 8)) (write-byte 3 o))
    (with-open-file (io p :direction :io :if-exists :overwrite :element-type '(unsigned-byte 8))
      (write-byte 9 io) (file-position io 0) (list (read-byte io) (read-byte io)))
    (fwb-read-all p))
  (9 2 3))

(deftest-compiled-only file-write-byte.fast-path-counted
  (let ((p (fwb-path)) (h0 (fwb-hits)))
    (with-open-file (o p :direction :output :if-exists :supersede :element-type '(unsigned-byte 8))
      (dotimes (i 10) (write-byte i o))                       ; 10 octets: the fast path
      (handler-case (write-byte 300 o) (error () nil)))        ; out of range: the general path
    (with-open-file (o p :direction :output :if-exists :supersede :element-type '(unsigned-byte 16))
      (write-byte 5 o))                                        ; another width: the general path
    (with-open-file (o p :direction :output :if-exists :supersede :element-type :default)
      (write-byte 5 o))                                        ; takes characters too: the general path
    (list (- (fwb-hits) h0)))
  (10))
