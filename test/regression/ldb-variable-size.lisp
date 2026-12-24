;;; (LDB (BYTE SIZE POS) X) with SIZE or POS a variable: no byte specifier is made, a size up to 62 is a shift and
;;; a mask, and every other size goes the way it did before. The answers are those of the definition.

(defun %lvs-oracle (size pos x)
  (logand (ash x (- pos)) (1- (ash 1 size))))

(defun %lvs-ldb (size pos x) (ldb (byte size pos) x))
(defun %lvs-ldb-size (size x) (ldb (byte size 3) x))
(defun %lvs-ldb-pos (pos x) (ldb (byte 5 pos) x))
(defun %lvs-typed (n p x)
  (declare (type (integer 0 32) n p) (type (unsigned-byte 32) x))
  (ldb (byte n p) x))

(defvar *lvs-xs* (list 0 1 -1 12345 -12345 (ash 1 31) (1- (ash 1 32)) most-positive-fixnum most-negative-fixnum
                       (+ (ash 1 70) 5) (- (+ (ash 1 70) 5)) (1- (ash 1 62)) (ash 1 62)))

(deftest ldb-variable-size.agrees-with-the-definition
  (let ((bad 0))
    (dolist (size '(0 1 5 31 32 61 62 63 64 70))
      (dolist (pos '(0 1 3 31 32 62 63 64 100))
        (dolist (x *lvs-xs*)
          (unless (and (eql (%lvs-ldb size pos x) (%lvs-oracle size pos x))
                       (eql (%lvs-ldb-size size x) (%lvs-oracle size 3 x))
                       (eql (%lvs-ldb-pos pos x) (%lvs-oracle 5 pos x)))
            (incf bad)))))
    bad)
  0)

(deftest ldb-variable-size.typed-arguments
  (let ((bad 0))
    (dolist (n '(0 1 5 16 31 32))
      (dolist (p '(0 1 3 16 31 32))
        (dolist (x '(0 1 255 65535 4294967295 3000000000))
          (unless (eql (%lvs-typed n p x) (%lvs-oracle n p x)) (incf bad)))))
    bad)
  0)

(deftest ldb-variable-size.evaluation-order
  (let ((log nil))
    (flet ((note (tag v) (push tag log) v))
      (list (ldb (byte (note :size 4) (note :pos 2)) (note :x #xabcd))
            (reverse log))))
  (#x3 (:size :pos :x)))

(deftest ldb-variable-size.errors-as-before
  (list (handler-case (%lvs-ldb 4 0 :not-an-integer) (error () :error))
        (handler-case (%lvs-ldb 4 0 1.5) (error () :error)))
  (:error :error))

(deftest-compiled-only ldb-variable-size.allocates-no-byte-specifier
  (let ((bytes (min-allocated-bytes-logged
                (lambda ()
                  (let ((acc 0) (n 5) (p 3))
                    (declare (type fixnum acc) (type (integer 0 32) n p))
                    (dotimes (i 100000) (incf acc (%lvs-typed n p 4294967280)))
                    acc)))))
    (< bytes 20000))
  t)
