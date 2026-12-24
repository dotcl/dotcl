;;; The portable 32-bit rotate (LOGIOR (LDB (BYTE 32 0) (ASH V S)) (ASH V (- S 32)))
;;; of a value in [0, 2^32) by a count in [0, 32] compiles to a rotate
;;; instruction, with the same results as the generic arithmetic.

(setf dotcl:*save-sil* t)

(declaim (inline %ri-rol32))
(defun %ri-rol32 (a s)
  (declare (type (unsigned-byte 32) a) (type (integer 0 32) s))
  (logior (ldb (byte 32 0) (ash a s)) (ash a (- s 32))))

(defun %ri-const (x) (declare (type (unsigned-byte 32) x)) (%ri-rol32 x 26))
(defun %ri-var (x s) (declare (type (unsigned-byte 32) x) (type (integer 0 32) s)) (%ri-rol32 x s))
(defun %ri-sigma (x)
  (declare (type (unsigned-byte 32) x))
  (logxor (%ri-rol32 x 30) (%ri-rol32 x 19) (%ri-rol32 x 10)))
(defun %ri-masked (x s)
  (declare (type (unsigned-byte 32) x) (type (integer 0 32) s))
  (logior (logand #xFFFFFFFF (ash x s)) (ash x (- s 32))))
(defun %ri-wide (x s)
  (declare (type (unsigned-byte 40) x) (type (integer 0 32) s))
  (logior (ldb (byte 32 0) (ash x s)) (ash x (- s 32))))

(defun %ri-ref (x s) (logior (ldb (byte 32 0) (ash x s)) (ash x (- s 32))))

(defun %ri-count (fn)
  (let ((s (%flat-text (dotcl:function-sil fn))) (n 0) (p 0))
    (loop (let ((q (search "RotateLeft32" s :start2 p)))
            (unless q (return n))
            (incf n)
            (setf p (1+ q))))))

(deftest-compiled-only rotate-idiom-32.emitted
  (list (%ri-count #'%ri-const) (%ri-count #'%ri-var) (%ri-count #'%ri-sigma)
        (%ri-count #'%ri-masked) (%ri-count #'%ri-wide))
  (1 1 3 1 0))

(deftest rotate-idiom-32.values
  (let ((bad nil))
    (dolist (x '(0 1 2 #x7fffffff #x80000000 #x80000001 #xdeadbeef #xfffffffe #xffffffff 12345))
      (dolist (s '(0 1 7 10 16 19 26 30 31 32))
        (unless (and (= (%ri-var x s) (%ri-ref x s))
                     (= (%ri-masked x s) (%ri-ref x s))
                     (= (%ri-const x) (%ri-ref x 26))
                     (= (%ri-sigma x) (logxor (%ri-ref x 30) (%ri-ref x 19) (%ri-ref x 10))))
          (push (list x s) bad))))
    bad)
  nil)

(deftest rotate-idiom-32.wide-value
  (loop for x in (quote (#x1ffffffff #xfffffffff #x123456789)) always (loop for s from 0 to 32 always (= (%ri-wide x s) (%ri-ref x s))))
  t)
