;;; regression: skip-under-interp
;;; (let ((f #'local)) ... (funcall f x)) where F is only ever called, never assigned, passed on or
;;; rebound, is the call (local x): a fixnum argument above the small-integer cache is passed raw,
;;; not boxed (24 bytes a call). Every other use of the variable keeps the ordinary funcall.

(defvar *lfa-sink* (make-array 1 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *lfa-log* nil)

(defun %lfa-bytes (thunk)
  (funcall thunk)
  (min-allocated-bytes-logged thunk 3))

(defun %lfa-alias (n)
  (declare (type fixnum n))
  (flet ((c (o) (declare (type fixnum o)) (setf (aref *lfa-sink* 0) (logand o 255)) nil))
    (let ((comp #'c) (start 1000000))
      (declare (type function comp) (type fixnum start))
      (dotimes (i n) (funcall comp start) (incf start 64))
      (aref *lfa-sink* 0))))

(defun %lfa-rebound (n)
  (declare (type fixnum n))
  (flet ((c (o) (declare (type fixnum o)) (push (list :c o) *lfa-log*) nil))
    (let ((comp #'c) (start 1000000))
      (declare (type fixnum start))
      (dotimes (i n)
        (funcall comp start)
        (let ((comp (lambda (o) (push (list :other o) *lfa-log*))))
          (funcall comp start))
        (incf start 64))
      nil)))

(defun %lfa-assigned (n)
  (declare (type fixnum n))
  (flet ((c (o) (declare (type fixnum o)) (push (list :c o) *lfa-log*) nil))
    (let ((comp #'c) (start 1000000))
      (declare (type fixnum start))
      (dotimes (i n)
        (funcall comp start)
        (setq comp (lambda (o) (push (list :other o) *lfa-log*)))
        (incf start 64))
      nil)))

(defun %lfa-applied (n)
  (declare (type fixnum n))
  (flet ((c (o) (declare (type fixnum o)) (push (list :c o) *lfa-log*) nil))
    (let ((comp #'c))
      (dotimes (i n) (apply comp (list (+ 1000000 i))) (funcall comp i))
      nil)))

(defun %lfa-shadowed-function (n)
  (declare (type fixnum n))
  (flet ((c (o) (push (list :outer o) *lfa-log*) nil))
    (let ((comp #'c))
      (dotimes (i n)
        (flet ((c (o) (push (list :inner o) *lfa-log*) nil))
          (funcall comp i)
          (c i)))
      nil)))

(deftest-compiled-only let-funcall-alias.no-allocation
  (list (< (%lfa-bytes (lambda () (%lfa-alias 100000))) 100000)
        (%lfa-alias 3))
  (t 192))

(deftest let-funcall-alias.other-uses
  (let ((run (lambda (f) (let ((*lfa-log* nil)) (funcall f 2) (reverse *lfa-log*)))))
    (list (funcall run #'%lfa-rebound)
          (funcall run #'%lfa-assigned)
          (funcall run #'%lfa-applied)
          (funcall run #'%lfa-shadowed-function)
          (funcall run #'%lfa-alias)))
  (((:c 1000000) (:other 1000000) (:c 1000064) (:other 1000064))
   ((:c 1000000) (:other 1000064))
   ((:c 1000000) (:c 0) (:c 1000001) (:c 1))
   ((:outer 0) (:inner 0) (:outer 1) (:inner 1))
   nil))

(deftest let-funcall-alias.threads
  (progn
    (require "dotcl-thread")
    (let* ((results (make-array 4 :initial-element nil))
           (ths (loop for k below 4
                      collect (let ((k k))
                                (funcall (intern "MAKE-THREAD" "DOTCL-THREAD")
                                         (lambda () (%lfa-alias 20000) (setf (svref results k) k)))))))
      (dolist (th ths) (funcall (intern "THREAD-JOIN" "DOTCL-THREAD") th))
      (coerce results 'list)))
  (0 1 2 3))
