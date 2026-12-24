;;; regression: skip-under-interp
;;; A DEFUN whose required parameters are declared in its body, the usual way and with no
;;; declaimed FTYPE, gets a typed entry: a parameter declared FIXNUM, a bounded INTEGER,
;;; (UNSIGNED-BYTE N) with N < 64 or DOUBLE-FLOAT arrives raw, any other parameter as an
;;; object, and the result is an object. The answers are those of the function without the
;;; entry, and a parameter outside its declared type is still a TYPE-ERROR naming the value.

(defun %dte-sig (name) (dotcl::%typed-entry-signature (fdefinition name)))

(defun %dte-fill (blk buf off)
  (declare (type (simple-array (unsigned-byte 32) (4)) blk)
           (type (simple-array (unsigned-byte 8) (*)) buf)
           (type fixnum off))
  (dotimes (i 4) (setf (aref blk i) (aref buf (+ off i))))
  (values))
(defun %dte-small (x flag) (declare (type (integer 0 3) x)) (+ x (if flag 1 0)))
(defun %dte-small3 (x flag) (declare (type (integer 0 3) x) (optimize (safety 3))) (+ x (if flag 1 0)))
(defun %dte-mixed (x n) (declare (double-float x) (type (unsigned-byte 16) n)) (* x n))
(defun %dte-six (a b c d e f)
  (declare (type fixnum a f)) (list (+ a f) b c d e))

;; Not eligible: no raw parameter, nothing declared, an optional parameter, more than six,
;; (UNSIGNED-BYTE 64) (no int64 representation), NOTINLINE in its own body.
(defun %dte-objects (v i) (declare (type (simple-array (unsigned-byte 8) (*)) v)) (aref v i))
(defun %dte-none (a b) (+ a b))
(defun %dte-opt (a &optional (b 1)) (declare (type fixnum a)) (+ a b))
(defun %dte-seven (a b c d e f g) (declare (type fixnum a)) (list a b c d e f g))
(defun %dte-u64 (a b) (declare (type (unsigned-byte 64) a)) (list a b))
(defun %dte-noinline (a b) (declare (type fixnum a) (notinline %dte-noinline)) (list a b))
;; A self-recursive function keeps its own recursion paths (deep recursion needs no more stack).
(defun %dte-rec (n b) (declare (type fixnum n)) (if (< n 1) b (+ 1 (%dte-rec (- n 1) b))))

;; A declaimed FTYPE decides, as before.
(declaim (ftype (function (t fixnum) t) %dte-ftype))
(defun %dte-ftype (a n) (declare (type (integer 0 3) n)) (list a n))

(defmacro %dte-rd (v i off) `(aref ,v (+ ,i ,off)))
(defun %dte-macro (buf off)
  (declare (type (simple-array (unsigned-byte 8) (*)) buf) (type fixnum off))
  (%dte-rd buf 1 off))
(defun %dte-generic (buf off)
  (declare (type (simple-array (unsigned-byte 8) (*)) buf) (type fixnum off))
  (list off (length buf)))
(defun %dte-allraw (a b) (declare (type fixnum a b)) (values a (+ a b) 3))
(deftest-emitting-only declared-typed-entry.signatures
  (mapcar #'%dte-sig '(%dte-fill %dte-small %dte-small3 %dte-mixed %dte-six %dte-allraw %dte-macro %dte-generic
                       %dte-objects %dte-none %dte-opt %dte-seven %dte-u64 %dte-noinline %dte-rec %dte-ftype))
  ("OOL>O" "LO>O" "LO>O" "DL>O" "LOOOOL>O" nil "OL>O" nil
   nil nil nil nil nil nil "LO>O" "OL>O"))

(defmacro %dte-err (form)
  `(handler-case ,form
     (type-error (c) (list :type-error (type-error-datum c)))
     (error (c) (list :error (type-of c)))))

(deftest declared-typed-entry.values
  (let ((blk (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0))
        (buf (make-array 8 :element-type '(unsigned-byte 8) :initial-contents '(1 2 3 4 5 6 7 8))))
    (list (multiple-value-list (%dte-fill blk buf 2)) (coerce blk 'list)
          (%dte-small 3 nil) (%dte-small 0 t) (%dte-small3 2 t)
          (%dte-mixed 1.5d0 4) (%dte-mixed 2d0 65535)
          (%dte-six 1 2 3 4 5 6)
          (%dte-objects buf 7) (%dte-none 1 2) (%dte-opt 1) (%dte-opt 1 5)
          (%dte-u64 (1- (expt 2 64)) 0)))
  (nil (3 4 5 6) 3 1 3 6.0d0 131070.0d0 (7 2 3 4 5) 8 3 2 6
   (18446744073709551615 0)))

(deftest declared-typed-entry.checks
  (let ((buf (make-array 8 :element-type '(unsigned-byte 8))))
    (list (%dte-err (%dte-small 4 t))
          (%dte-err (%dte-small -1 t))
          (%dte-err (%dte-small 'a t))
          (%dte-err (%dte-small 1.5 t))
          (%dte-err (%dte-small3 9 t))
          (%dte-err (%dte-mixed 1 2))
          (%dte-err (%dte-mixed 1d0 -1))
          (%dte-err (%dte-mixed 1d0 65536))
          (%dte-err (%dte-fill (make-array 4 :element-type '(unsigned-byte 32)) buf 1.5))
          (%dte-err (%dte-fill (make-array 4 :element-type '(unsigned-byte 32)) buf (expt 2 70)))
          (%dte-err (%dte-small 3 nil))))
  ((:type-error 4) (:type-error -1) (:type-error a) (:type-error 1.5) (:type-error 9)
   (:type-error 1) (:type-error -1) (:type-error 65536) (:type-error 1.5) (:type-error 1180591620717411303424) 3))

;; The entry is for a call the compiler can make raw; a call through FUNCALL, APPLY, #'F and
;; MAPCAR still reaches the ordinary entry and gives the same answers.
(deftest declared-typed-entry.indirect-calls
  (list (funcall #'%dte-small 2 t)
        (apply #'%dte-small '(1 nil))
        (mapcar #'%dte-small '(0 1 2 3) '(t nil t nil))
        (funcall 'dotcl::%typed-entry-signature #'%dte-none)
        (%dte-err (funcall #'%dte-small 9 t)))
  (3 1 (1 1 3 3) nil (:type-error 9)))

;; A redefinition replaces the entry: without the declaration there is none.
(defun %dte-redef (a b) (declare (type fixnum a)) (list (+ a 0) b))
;; EVAL of a DEFUN under :INTERPRET is interpreted: no typed entry to read back.
(deftest-compiled-only declared-typed-entry.redefinition
  (list (%dte-sig '%dte-redef)
        (progn (eval '(defun %dte-redef (a b) (list a b))) (%dte-sig '%dte-redef))
        (%dte-redef 1 2)
        (progn (eval '(defun %dte-redef (a b) (declare (type (integer 0 9) b)) (list a (+ b 0))))
               (%dte-sig '%dte-redef))
        (%dte-err (%dte-redef 1 10)))
  ("LO>O" nil (1 2) "OL>O" (:type-error 10)))
