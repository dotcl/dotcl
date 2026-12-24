;;; A keyword-constructor call that leaves out a slot whose initform reads a global special variable
;;; (closure-common's xstream: (os-buffer +null-octet-buffer+)) is built directly, as a call that leaves out a
;;; slot with a constant initform is, not through the &KEY parse of the constructor.

(defvar *scsi-default* (list :default))
(defvar *scsi-counter* 0)

(defstruct (scsi-a (:constructor make-scsi-a/low) (:copier nil))
  (buf nil) (extra *scsi-default*) (n 0 :type fixnum) (name nil) (k1 1) (k2 2) (k3 3) (k4 4) (k5 5))
(defstruct (scsi-b (:constructor make-scsi-b/low) (:copier nil))
  (buf nil) (extra :const) (n 0 :type fixnum) (name nil) (k1 1) (k2 2) (k3 3) (k4 4) (k5 5))

(defun %scsi-build-a (x) (make-scsi-a/low :buf x :n 3 :name :a))
(defun %scsi-build-a-bad () (make-scsi-a/low :buf 1 :n :not-a-number))
(defun %scsi-build-b (x) (make-scsi-b/low :buf x :n 3 :name :a))
;; The supplied values are evaluated before the initform is read, as the constructor does.
(defun %scsi-order () (make-scsi-a/low :buf (progn (setf *scsi-default* (list :changed)) 1) :n 2))
;; A special binding of the caller is seen by the constructor and by the rewritten call alike.
(defun %scsi-bound () (let ((*scsi-default* (list :bound))) (make-scsi-a/low :buf 1)))

(defun %scsi-alloc () (dotnet:static "System.GC" "GetAllocatedBytesForCurrentThread"))

;; Bytes per call, the least of five windows of 50 calls after a warm-up: an allocation that is not the call's (the runtime
;; compiling or promoting a method on this thread, a stray collection under load) lands in one window and not in all five.
(defun %scsi-bytes (fn x)
  (dotimes (k 200) (funcall fn x))
  (loop repeat 5
        minimize (let ((a (%scsi-alloc)))
                   (dotimes (k 50) (funcall fn x))
                   (floor (- (%scsi-alloc) a) 50))))

(deftest %scsi-values
  (progn
    (setf *scsi-default* (list :default))
    (let ((a (%scsi-build-a 7)) (b (%scsi-build-b 7)))
      (list (scsi-a-buf a) (scsi-a-extra a) (scsi-a-n a) (scsi-a-name a) (scsi-a-k5 a)
            (scsi-b-extra b)
            (scsi-a-extra (%scsi-order))
            (scsi-a-extra (%scsi-bound))
            (handler-case (%scsi-build-a-bad) (type-error () :type-error) (error () :error)))))
  (7 (:default) 3 :a 5 :const (:changed) (:bound) :type-error))

;; The shape of closure-common's xstream: typed slots, and a special-variable initform left out of the call.
(defvar *scsi-nob* (make-array 0 :element-type '(unsigned-byte 8)))
(deftype %scsi-index () '(unsigned-byte 16))
(defstruct (scsi-xs (:constructor make-scsi-xs/low) (:copier nil))
  (buffer *scsi-nob* :type (simple-array (unsigned-byte 16) (*)))
  (read-ptr 0 :type %scsi-index) (fill-ptr 0 :type %scsi-index)
  (os-buffer *scsi-nob* :type (simple-array (unsigned-byte 8) (*)))
  (os-left-start 0 :type %scsi-index) (os-left-end 0 :type %scsi-index)
  (speed 0 :type %scsi-index) (full-speed 0 :type %scsi-index)
  os-stream (encoding :utf-8) (name nil) (plist nil)
  (line-number 1 :type integer) (line-start 0 :type integer) (buffer-start 0 :type integer))
(defun %scsi-xs (b) (make-scsi-xs/low :buffer b :read-ptr 0 :fill-ptr 1 :speed 1 :os-stream nil :name nil))

(deftest %scsi-xs-values
  (let* ((b (make-array 2 :element-type '(unsigned-byte 16))) (x (%scsi-xs b)))
    (list (eq (scsi-xs-buffer x) b) (eq (scsi-xs-os-buffer x) *scsi-nob*) (scsi-xs-fill-ptr x) (scsi-xs-speed x)
          (scsi-xs-encoding x) (scsi-xs-line-number x)
          (handler-case (make-scsi-xs/low :buffer b :read-ptr -1) (type-error () :type-error) (error () :error))))
  (t t 1 1 :utf-8 1 :type-error))

(deftest-emitting-only %scsi-xs-built-directly
  (let ((b (make-array 2 :element-type '(unsigned-byte 16))))
    (dotimes (k 200) (%scsi-xs b))
    (list (< (loop repeat 5
                   minimize (let ((a (%scsi-alloc)))
                              (dotimes (k 50) (%scsi-xs b))
                              (floor (- (%scsi-alloc) a) 50)))
             320)))
  (t))
