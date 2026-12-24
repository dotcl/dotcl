;;; (SETF (AREF V I) (F ...)) into an integer array with F an inline function (ironclad's MOD32+): the value
;;; bound to a temporary by the setf expansion of a structure accessor is stored raw, not boxed to be unboxed
;;; (8 Fixnums a SHA-256 block). And (MULTIPLE-VALUE-BIND VARS (F ...) ...) with F an inline function that
;;; ends in (VALUES ...) binds like the LETs it means (nibbles' ARRAY-DATA-AND-OFFSETS).

(declaim (inline %as-m32+) (ftype (function ((unsigned-byte 32) (unsigned-byte 32)) (unsigned-byte 32)) %as-m32+))
(defun %as-m32+ (a b) (declare (type (unsigned-byte 32) a b)) (ldb (byte 32 0) (+ a b)))

(defstruct (%as-regs (:type (vector (unsigned-byte 32))) (:constructor %as-make-regs ())) (a 0) (b 0))
(deftype %as-regs () '(simple-array (unsigned-byte 32) (2)))

(defun %as-step (r x)
  (declare (type %as-regs r) (type (unsigned-byte 32) x))
  (setf (%as-regs-a r) (%as-m32+ (%as-regs-a r) x))
  (setf (aref r 1) (%as-m32+ (aref r 1) (%as-regs-a r)))
  nil)

(defun %as-bytes (n)
  (let ((r (%as-make-regs)))
    (setf (%as-regs-a r) #xdeadbeef (%as-regs-b r) #xcafebabe)
    (dotimes (i 100) (%as-step r 7))
    (min-allocated-bytes-logged (lambda () (dotimes (i n) (%as-step r 7))
      ))))

(deftest-compiled-only array-store-inline.no-allocation
  (< (%as-bytes 100000) 100000)
  t)

(deftest array-store-inline.values
  (let ((r (%as-make-regs)))
    (setf (%as-regs-a r) #xffffffff (%as-regs-b r) 1)
    (%as-step r 1)
    (let ((first (copy-seq r)))
      (%as-step r #xffffffff)
      (%as-step r 0)
      (list (coerce first 'list) (coerce r 'list))))
  ((0 1) (#xffffffff #xffffffff)))

(declaim (inline %as-split))
(defun %as-split (v start end) (values v start (or end (length v))))

(defun %as-sum (vec index)
  (declare (type (simple-array (unsigned-byte 8) (*)) vec) (type fixnum index))
  (multiple-value-bind (vec start end) (%as-split vec index (+ index 2))
    (declare (type fixnum start end))
    (+ (aref vec start) (* 256 (aref vec (1+ start))) (* 65536 (- end start)))))

;; the body names START: an outer variable, not the one the inline function binds
(defun %as-capture (vec start)
  (declare (type (simple-array (unsigned-byte 8) (*)) vec) (type fixnum start))
  (multiple-value-bind (a b c) (%as-split vec 3 nil)
    (list (length a) b c start)))

(deftest array-store-inline.multiple-value-bind
  (let ((v (coerce '(1 2 3 4 5) '(simple-array (unsigned-byte 8) (*)))))
    (list (%as-sum v 0) (%as-sum v 2) (%as-capture v 77)))
  (131585 132099 (5 3 5 77)))
