;;; READ-BYTE, READ-CHAR, PEEK-CHAR and UNREAD-CHAR on a Gray stream call the stream's generic
;;; function the way any other call of it is made: no argument array, and the generic function
;;; found once and kept rather than looked up in its package by name on every call. They cost
;;; 32 bytes a call (the argument array) and a string lookup each, which made an
;;; octet-at-a-time reader such as RFC2388's multipart parser spend most of its time here.
;;; Allocation is the measure, so the test does not depend on time.
(require "dotcl-gray")

(defclass %grd-bin (dotcl-gray:fundamental-binary-input-stream) ())
(defmethod dotcl-gray:stream-read-byte ((s %grd-bin)) 7)

(defclass %grd-chr (dotcl-gray:fundamental-character-input-stream)
  ((pending :initform nil :accessor %grd-pending)))
(defmethod dotcl-gray:stream-read-char ((s %grd-chr))
  (if (%grd-pending s) (pop (%grd-pending s)) #\a))
(defmethod dotcl-gray:stream-unread-char ((s %grd-chr) c) (push c (%grd-pending s)) nil)
(defmethod dotcl-gray:stream-peek-char ((s %grd-chr)) #\a)

(defvar *grd-b* (make-instance '%grd-bin))
(defvar *grd-c* (make-instance '%grd-chr))

(defun %grd-read-byte (n) (declare (fixnum n)) (let ((r 0)) (dotimes (i n r) (setq r (read-byte *grd-b*)))))
(defun %grd-read-char (n) (declare (fixnum n)) (let ((r nil)) (dotimes (i n r) (setq r (read-char *grd-c*)))))
(defun %grd-peek-char (n) (declare (fixnum n)) (let ((r nil)) (dotimes (i n r) (setq r (peek-char nil *grd-c*)))))
(defun %grd-unread (n) (declare (fixnum n))
  (dotimes (i n) (unread-char (read-char *grd-c*) *grd-c*)) nil)

(deftest-compiled-only gray-read-dispatch-allocation.read-byte
  (< (bytes-per-op #'%grd-read-byte) 16)
  t)

(deftest-compiled-only gray-read-dispatch-allocation.read-char
  (< (bytes-per-op #'%grd-read-char) 16)
  t)

(deftest-compiled-only gray-read-dispatch-allocation.peek-char
  (< (bytes-per-op #'%grd-peek-char) 16)
  t)

;;; The answers are the same: end of file, the eof value and the values of the generic function.
(defclass %grd-eof (dotcl-gray:fundamental-binary-input-stream) ((n :initform 2)))
(defmethod dotcl-gray:stream-read-byte ((s %grd-eof))
  (if (plusp (slot-value s 'n)) (progn (decf (slot-value s 'n)) (values 5 :extra)) :eof))

(deftest gray-read-dispatch-allocation.eof-and-values
  (let ((s (make-instance '%grd-eof)))
    (list (read-byte s) (read-byte s) (read-byte s nil :end)
          (handler-case (read-byte s) (end-of-file () :eof-error))))
  (5 5 :end :eof-error))
