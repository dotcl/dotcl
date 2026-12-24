;;; PEEK-CHAR with T or a character on a Gray stream reads characters and puts back only the one it
;;; stops at; WRITE-SEQUENCE of a string on a Gray character stream is one STREAM-WRITE-STRING.

(require "dotcl-gray")

(defvar *gps-log* nil)

(defclass gps-in (dotcl-gray:fundamental-character-input-stream)
  ((s :initform "  abc" :accessor gps-s) (p :initform 0 :accessor gps-p)))
(defmethod dotcl-gray:stream-read-char ((x gps-in))
  (push :read-char *gps-log*)
  (if (< (gps-p x) (length (gps-s x))) (prog1 (char (gps-s x) (gps-p x)) (incf (gps-p x))) :eof))
(defmethod dotcl-gray:stream-unread-char ((x gps-in) c)
  (push (list :unread c) *gps-log*) (decf (gps-p x)) nil)

(defclass gps-out (dotcl-gray:fundamental-character-output-stream) ())
(defmethod dotcl-gray:stream-write-char ((x gps-out) c) (push (list :wc c) *gps-log*) c)
(defmethod dotcl-gray:stream-line-column ((x gps-out)) nil)
(defclass gps-out2 (gps-out) ())
(defmethod dotcl-gray:stream-write-string ((x gps-out2) s &optional (st 0) e)
  (push (list :ws s st e) *gps-log*) s)

(defun gps-run (thunk)
  (setf *gps-log* nil)
  (let ((r (funcall thunk))) (list r (reverse *gps-log*))))

(deftest gray-peek.t-unreads-once
  (gps-run (lambda () (peek-char t (make-instance 'gps-in))))
  (#\a (:read-char :read-char :read-char (:unread #\a))))

(deftest gray-peek.char-unreads-once
  (gps-run (lambda () (peek-char #\c (make-instance 'gps-in))))
  (#\c (:read-char :read-char :read-char :read-char :read-char (:unread #\c))))

(deftest gray-peek.char-then-read
  (let ((s (make-instance 'gps-in)))
    (list (peek-char #\b s) (read-char s) (read-char s)))
  (#\b #\b #\c))

(deftest gray-peek.eof-and-nil-type
  (let ((s (make-instance 'gps-in)))
    (list (peek-char #\z s nil :eof) (peek-char nil s nil :eof)))
  (:eof :eof))

(deftest gray-peek.nil-type-unchanged
  (let ((s (make-instance 'gps-in)))
    (list (peek-char nil s) (read-char s)))
  (#\Space #\Space))

(deftest gray-write-sequence.string-is-one-write-string
  (list (gps-run (lambda () (write-sequence "ab" (make-instance 'gps-out2))))
        (gps-run (lambda () (write-sequence "abc" (make-instance 'gps-out2) :start 1 :end 2)))
        (gps-run (lambda () (write-sequence "ab" (make-instance 'gps-out))))
        (gps-run (lambda () (write-sequence '(#\a #\b) (make-instance 'gps-out2)))))
  (("ab" ((:ws "ab" 0 2)))
   ("abc" ((:ws "abc" 1 2)))
   ("ab" ((:wc #\a) (:wc #\b)))
   ((#\a #\b) ((:wc #\a) (:wc #\b)))))
