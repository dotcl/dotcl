;;; regression: skip-under-interp
;;; (FUNCALL F ARG...) of a function kept in a variable (an :ENCRYPT-FUNCTION slot, a callback) passes
;;; the arguments the compiler knows to be fixnums or doubles raw when F has a typed entry of the
;;; matching signature: a fixnum above the small-integer cache is 24 bytes per call otherwise. When F
;;; has another entry (an ordinary function, a closure, a redefinition, another signature) the call is
;;; the ordinary one and gives the same answer.

(defvar *fte-blk* (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *fte-buf* (make-array 2100000 :element-type '(unsigned-byte 8) :initial-element 7))

(defun %fte-sig (name) (dotcl::%typed-entry-signature (fdefinition name)))
(defun %fte-bytes (thunk)
  (funcall thunk)
  (min-allocated-bytes-logged thunk 3))

(defun %fte-get (blk buf off)
  (declare (type (simple-array (unsigned-byte 32) (4)) blk)
           (type (simple-array (unsigned-byte 8) (*)) buf) (type (integer 0 4000000) off))
  (setf (aref blk 0) (+ (aref buf off) 1))
  nil)

(defun %fte-scale (i f) (declare (type fixnum i) (type double-float f)) (* f i))

(defun %fte-run (f n blk buf)
  (declare (type function f) (type fixnum n) (type (simple-array (unsigned-byte 32) (4)) blk))
  (let ((off 1000000)) (declare (type fixnum off))
    (dotimes (i n) (funcall f blk buf off) (incf off 4))
    (aref blk 0)))

(defun %fte-run-d (f n)
  (declare (type function f) (type fixnum n))
  (let ((s 0d0)) (declare (type double-float s))
    (dotimes (i n) (incf s (the double-float (funcall f i 0.5d0))))
    s))

(deftest-emitting-only funcall-typed-entry.signature
  (list (%fte-sig '%fte-get) (%fte-sig '%fte-scale))
  ("OOL>O" "LD>D"))

(deftest-compiled-only funcall-typed-entry.no-allocation
  (list (< (%fte-bytes (lambda () (%fte-run #'%fte-get 100000 *fte-blk* *fte-buf*))) 100000)
        (%fte-run #'%fte-get 10 *fte-blk* *fte-buf*))
  (t 8))

;; Other kinds of function reach the ordinary entry and answer the same.
(defun %fte-plain (blk buf off) (setf (aref blk 0) (+ off 1)) nil)
(defun %fte-values (blk buf off) (values (setf (aref blk 0) 5) off))
(defun %fte-small (blk buf off) (declare (type (integer 0 3) off)) (setf (aref blk 0) off) nil)

(deftest funcall-typed-entry.other-functions
  (let ((blk (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0))
        (buf *fte-buf*)
        (seen nil))
    (list (%fte-run #'%fte-plain 3 blk buf)
          (%fte-run (lambda (blk buf off) (declare (ignore buf)) (setf (aref blk 0) (logand off 255)) nil) 3 blk buf)
          (%fte-run (lambda (blk buf off) (declare (ignore buf)) (push off seen) (setf (aref blk 0) 9) nil) 3 blk buf)
          (reverse seen)
          (%fte-run #'%fte-values 2 blk buf)
          (handler-case (%fte-run #'%fte-small 1 blk buf) (type-error (c) (list :type-error (type-error-datum c))))
          (%fte-run (symbol-function '%fte-plain) 2 blk buf)))
  (1000009 72 9 (1000000 1000004 1000008) 5 (:type-error 1000000) 1000005))

;; The function kept in the variable is replaced: by one with another signature, an ordinary one.
(defun %fte-redef (blk buf off) (declare (type (simple-array (unsigned-byte 32) (4)) blk) (type (simple-array (unsigned-byte 8) (*)) buf) (type fixnum off)) (setf (aref blk 0) (+ off 1)) nil)
(deftest funcall-typed-entry.replaced
  (let ((blk (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0)))
    (let ((f #'%fte-redef))
      (list (%fte-run f 2 blk *fte-buf*)
            (progn (eval '(defun %fte-redef (blk buf off) (setf (aref blk 0) (* 2 off)) nil))
                   (%fte-run #'%fte-redef 2 blk *fte-buf*))
            (%fte-run f 2 blk *fte-buf*))))
  (1000005 2000008 1000005))

(deftest funcall-typed-entry.doubles
  (list (%fte-run-d #'%fte-scale 4)
        (%fte-run-d (lambda (i f) (* f i)) 4)
        (%fte-run-d (lambda (i f) (declare (ignore i)) (+ f 1)) 4))
  (3.0d0 3.0d0 6.0d0))

;; A call whose result is used for its multiple values, a tail call, and APPLY are not touched.
(defun %fte-mv (f) (declare (type function f)) (multiple-value-list (funcall f *fte-blk* *fte-buf* 1000000)))
(defun %fte-tail (f n) (declare (type function f) (type fixnum n)) (funcall f *fte-blk* *fte-buf* n))
(deftest funcall-typed-entry.other-positions
  (list (%fte-mv #'%fte-values) (%fte-mv #'%fte-get) (%fte-tail #'%fte-get 1000000)
        (apply #'%fte-get (list *fte-blk* *fte-buf* 1000000)))
  ((5 1000000) (nil) nil nil))

(deftest funcall-typed-entry.threads
  (progn
    (require "dotcl-thread")
    (let* ((results (make-array 4 :initial-element nil))
           (ths (loop for k below 4
                      collect (let ((k k) (blk (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0)))
                                (funcall (intern "MAKE-THREAD" "DOTCL-THREAD")
                                         (lambda () (setf (svref results k) (%fte-run #'%fte-get 1000 blk *fte-buf*))))))))
      (dolist (th ths) (funcall (intern "THREAD-JOIN" "DOTCL-THREAD") th))
      (coerce results 'list)))
  (8 8 8 8))

;; A closure whose declared fixnum parameter is assigned (an offset stepped in a loop) keeps it in an
;; integer slot: the assignment does not box.
(defun %fte-make-runner (efun)
  (declare (type function efun))
  (lambda (in out in-start in-end out-start)
    (declare (type (simple-array (unsigned-byte 8) (*)) in out) (type fixnum in-start in-end out-start))
    (let ((offset in-start)) (declare (type fixnum offset))
      (loop while (<= offset (- in-end 16))
            do (funcall efun nil in offset out out-start) (incf offset 16) (incf out-start 16))
      out-start)))
(defun %fte-copy (ctx in off out os)
  (declare (ignore ctx) (type (simple-array (unsigned-byte 8) (*)) in out) (type (integer 0 4000000) off os))
  (setf (aref out os) (aref in off)) nil)
(defvar *fte-out* (make-array 2100000 :element-type '(unsigned-byte 8) :initial-element 0))
(deftest-compiled-only funcall-typed-entry.closure-parameter
  (let ((run (%fte-make-runner #'%fte-copy)))
    (list (< (%fte-bytes (lambda () (funcall run *fte-buf* *fte-out* 0 1600000 0))) 100000)
          (funcall run *fte-buf* *fte-out* 0 64 5)
          (funcall run *fte-buf* *fte-out* 0 15 5)
          (funcall run *fte-buf* *fte-out* 0 16 0)))
  (t 69 5 16))

;; The multiple-value check looks at the value of the function, not at every VALUES or FLOOR in it.
(defun %fte-local-mv (buf n)
  (declare (type (simple-array (unsigned-byte 8) (*)) buf) (type (integer 0 100) n))
  (do ((r (truncate n 2) (1- r)) (s 0 (+ s (aref buf r)))) ((zerop r) s)))
(defun %fte-tail-floor (buf n) (declare (type (simple-array (unsigned-byte 8) (*)) buf) (type fixnum n)) (floor (+ n (aref buf 0)) 3))
(defun %fte-tail-values (buf n) (declare (type (simple-array (unsigned-byte 8) (*)) buf) (type fixnum n)) (values n (aref buf 0)))
(defun %fte-return-values (buf n)
  (declare (type (simple-array (unsigned-byte 8) (*)) buf) (type fixnum n))
  (dotimes (i n) (when (> i 2) (return (values i n)))) 0)
(defun %fte-mvb-inside (buf n)
  (declare (type (simple-array (unsigned-byte 8) (*)) buf) (type fixnum n))
  (multiple-value-bind (q r) (floor (+ n (aref buf 0)) 3) (+ q r)))
(deftest-emitting-only funcall-typed-entry.multiple-values-in-the-tail-only
  (mapcar #'%fte-sig '(%fte-local-mv %fte-tail-floor %fte-tail-values %fte-return-values %fte-mvb-inside))
  ("OL>O" nil nil nil "OL>O"))
