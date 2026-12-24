;;; A variable bound to a right shift of a value of unknown size, under a
;;; 64-bit mask, can hold any (unsigned-byte 64) value: the shifted bits come
;;; down from above when the operand is negative or a bignum.  It must not be
;;; taken for a fixnum.  The three-argument comparisons bind such variables.

(defun u64ws-cmp3-lt (a) (< (ldb (byte 64 63) a) 5 10))
(defun u64ws-cmp3-eq (a) (= (ldb (byte 64 63) a) 5 10))
(defun u64ws-cmp3-mid (a) (<= 0 (ldb (byte 64 63) a) 10))
(defun u64ws-cmp3-wide (a) (< 0 (ldb (byte 64 63) a) (expt 2 65)))
(defun u64ws-cmp4 (a) (> (expt 2 65) (ldb (byte 64 32) a) 4294967296 0))
(defun u64ws-cmp5 (a) (/= 1 2 (logand (ash a -32) 18446744073709551615) 3 4))
(defun u64ws-bound (d) (let ((k (ldb (byte 64 32) d))) (list k)))
(defun u64ws-discard (d) (let ((k (ldb (byte 64 32) d))) (logand k 5) 7))
(defun u64ws-the (d)
  (let ((k (ldb (byte 64 32) d))) (logand k 18446744073709551615) k))
(defun u64ws-closure (c d)
  (declare (type (unsigned-byte 64) c))
  (let ((fn (lambda (k) (logand k 18446744073709551615) c)))
    (funcall fn (ldb (byte 64 32) d))))

(defun u64ws-run (f)
  (loop for a in (list -1 (1- (expt 2 63)) (expt 2 63) (1- (expt 2 64))
                       (- (expt 2 63)) (expt 2 65) (- -1 (expt 2 64)))
        collect (funcall f a)))

(deftest u64-word-shift-bound.cmp3-lt (u64ws-run #'u64ws-cmp3-lt)
  (nil t t t nil t nil))
(deftest u64-word-shift-bound.cmp3-eq (u64ws-run #'u64ws-cmp3-eq)
  (nil nil nil nil nil nil nil))
(deftest u64-word-shift-bound.cmp3-mid (u64ws-run #'u64ws-cmp3-mid)
  (nil t t t nil t nil))
(deftest u64-word-shift-bound.cmp3-wide (u64ws-run #'u64ws-cmp3-wide)
  (t nil t t t t t))
(deftest u64-word-shift-bound.cmp4 (u64ws-run #'u64ws-cmp4)
  (t nil nil nil t t t))
(deftest u64-word-shift-bound.cmp5 (u64ws-run #'u64ws-cmp5)
  (t t t t t t t))
(deftest u64-word-shift-bound.bound (u64ws-run #'u64ws-bound)
  ((18446744073709551615) (2147483647) (2147483648) (4294967295)
   (18446744071562067968) (8589934592) (18446744069414584319)))
(deftest u64-word-shift-bound.discard (u64ws-run #'u64ws-discard)
  (7 7 7 7 7 7 7))
(deftest u64-word-shift-bound.the (u64ws-run #'u64ws-the)
  (18446744073709551615 2147483647 2147483648 4294967295
   18446744071562067968 8589934592 18446744069414584319))
(deftest u64-word-shift-bound.closure
    (u64ws-run (lambda (d) (u64ws-closure 18446744073709551615 d)))
  (18446744073709551615 18446744073709551615 18446744073709551615
   18446744073709551615 18446744073709551615 18446744073709551615
   18446744073709551615))
