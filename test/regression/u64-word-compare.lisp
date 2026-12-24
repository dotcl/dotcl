;;; A comparison of two operands that are (unsigned-byte 64) words whatever their values (an element or
;;; a local of that type, a constant below 2^64, a LOGAND / LDB with such a mask) is an unsigned machine
;;; compare, the sums and masks computed in the 64-bit lane: the carry test of a 64-bit add makes no bignum.

(defmacro %u64c-def (name op)
  `(defun ,name (x y) (declare (type (unsigned-byte 64) x y)) (,op (ldb (byte 64 0) (+ x y)) x)))
(%u64c-def %u64c-lt <) (%u64c-def %u64c-le <=) (%u64c-def %u64c-gt >)
(%u64c-def %u64c-ge >=) (%u64c-def %u64c-eq =) (%u64c-def %u64c-ne /=)

(defun %u64c-carries (xs n)
  (declare (type (simple-array (unsigned-byte 64) (*)) xs) (fixnum n))
  (let ((c 0) (m (length xs)))
    (declare (fixnum c m))
    (dotimes (i n)
      (let ((x (aref xs (mod i m))) (y (aref xs (mod (+ i 1) m))))
        (declare (type (unsigned-byte 64) x y))
        (when (< (ldb (byte 64 0) (+ x y)) x) (incf c))))
    c))

(defun %u64c-generic (op x y)
  (let ((s (mod (+ x y) (ash 1 64))))
    (funcall op s x)))

(defparameter *%u64c-words*
  (list 0 1 2 (1- (ash 1 62)) (ash 1 62) (1- (ash 1 63)) (ash 1 63) (1+ (ash 1 63)) (- (ash 1 64) 2) (1- (ash 1 64))))

(deftest u64-word-compare.values-equal-the-generic-compare
  (let ((bad '()))
    (dolist (x *%u64c-words*)
      (dolist (y *%u64c-words*)
        (loop for (name op) in '((%u64c-lt <) (%u64c-le <=) (%u64c-gt >) (%u64c-ge >=) (%u64c-eq =) (%u64c-ne /=))
              unless (eq (and (funcall name x y) t) (and (%u64c-generic op x y) t))
                do (push (list name x y) bad))))
    bad)
  nil)

(deftest u64-word-compare.carry-count
  (let ((xs (make-array 4 :element-type '(unsigned-byte 64))))
    (setf (aref xs 0) (1- (ash 1 64)) (aref xs 1) 1 (aref xs 2) (ash 1 63) (aref xs 3) (ash 1 63))
    (list (%u64c-carries xs 4)
          (loop for i below 4
                count (let ((x (aref xs i)) (y (aref xs (mod (1+ i) 4)))) (< (mod (+ x y) (ash 1 64)) x)))))
  (3 3))

(deftest-compiled-only u64-word-compare.no-bignum
  (let ((xs (make-array 4 :element-type '(unsigned-byte 64))))
    (setf (aref xs 0) (1- (ash 1 64)) (aref xs 1) 1 (aref xs 2) (ash 1 63) (aref xs 3) (ash 1 63))
    (%u64c-carries xs 100)
    (< (min-allocated-bytes-logged (lambda () (%u64c-carries xs 100000))) 2000))
  t)
