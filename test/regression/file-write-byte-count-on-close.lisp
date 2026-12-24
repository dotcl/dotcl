;;; The count of WRITE-BYTE calls that took the plain path is kept on the stream and added to the global
;;; diagnostic count when the stream closes (a count in thread-local storage on every byte was a measurable
;;; part of the call). What is written, and what is rejected, does not depend on it.

(defvar *fwc-n* 0)

(defun fwc-hits () (dotnet:static "DotCL.Runtime" "WriteByteFastHits"))

(deftest-compiled-only file-write-byte-count.added-on-close
  (let ((p (format nil "~A/fwc-~D.dat" (regression-temp-dir) (incf *fwc-n*))) (h0 (fwc-hits)) open closed)
    (with-open-file (o p :direction :output :if-exists :supersede :element-type '(unsigned-byte 8))
      (dotimes (i 7) (write-byte i o))
      (setf open (- (fwc-hits) h0)))
    (setf closed (- (fwc-hits) h0))
    (list open closed))
  (0 7))

(deftest file-write-byte-count.bytes-written
  (let ((p (format nil "~A/fwc-~D.dat" (regression-temp-dir) (incf *fwc-n*))))
    (with-open-file (o p :direction :output :if-exists :supersede :element-type '(unsigned-byte 8))
      (dotimes (i 300) (write-byte (mod i 256) o))
      (close o)
      (close o))
    (with-open-file (i p :element-type '(unsigned-byte 8))
      (list (file-length i) (read-byte i) (progn (file-position i 255) (read-byte i)) (read-byte i))))
  (300 0 255 0))
