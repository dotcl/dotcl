;;; 64-bit word arithmetic that carries a value through a table read, an inline function that returns
;;; two words, a normalising shift and a one-bit extract, as a decimal-to-double converter does, keeps
;;; the words in raw slots: no bignum is made for a word of 2^63 or more on the way.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *%uwl-table*
    (let ((a (make-array 64 :element-type '(unsigned-byte 64))))
      (dotimes (i 64 a)
        (setf (aref a i) (logior #x8000000000000000 (ldb (byte 63 0) (* (1+ i) #x9E3779B97F4A7C15))))))))

(declaim (inline %uwl-mul))
(defun %uwl-mul (x y)
  (declare (type (unsigned-byte 64) x y))
  (let* ((x0 (ldb (byte 32 0) x))
         (x1 (ldb (byte 32 32) x))
         (y0 (ldb (byte 32 0) y))
         (y1 (ldb (byte 32 32) y))
         (w0 (ldb (byte 64 0) (* x0 y0)))
         (t0 (ldb (byte 64 0) (+ (* x1 y0) (ash w0 -32))))
         (w1 (ldb (byte 32 0) t0))
         (w2 (ldb (byte 32 32) t0))
         (w1 (ldb (byte 64 0) (+ w1 (* x0 y1))))
         (hi (ldb (byte 64 0) (+ (* x1 y1) w2 (ash w1 -32))))
         (lo (ldb (byte 64 0) (* x y))))
    (values hi lo)))

(defmacro %uwl-shl (x n) `(ldb (byte 64 0) (ash ,x (logand ,n 63))))
(defmacro %uwl-shr (x n) `(ldb (byte 64 0) (ash ,x (- (logand ,n 63)))))

;; The table element, folded to a fixnum.
(defun %uwl-read (i)
  (declare (type (integer 0 63) i))
  (logand (logxor (aref #.*%uwl-table* i) 5) 255))

;; Normalise, multiply by a table word, fold both halves.
(declaim (inline %uwl-lane))
(defun %uwl-lane (m i)
  (declare (type (unsigned-byte 64) m) (type (integer 0 63) i))
  (when (plusp m)
    (let* ((clz (- 64 (integer-length m)))
           (n (%uwl-shl m clz)))
      (multiple-value-bind (hi lo) (%uwl-mul n (aref #.*%uwl-table* i))
        (logand (logxor hi lo) 255)))))

;; A one-bit extract that is then the count of a shift.
(declaim (inline %uwl-msb))
(defun %uwl-msb (x)
  (declare (type (unsigned-byte 64) x))
  (let* ((msb (%uwl-shr x 63))
         (r (%uwl-shr x (+ msb 9))))
    (logand (logxor r msb) 255)))

(defun %uwl-lane-reference (m i)
  (let* ((clz (- 64 (integer-length m)))
         (n (ldb (byte 64 0) (ash m clz)))
         (p (* n (aref *%uwl-table* i))))
    (logand (logxor (ldb (byte 64 64) p) (ldb (byte 64 0) p)) 255)))

(defun %uwl-msb-reference (x)
  (let* ((msb (ldb (byte 1 63) x))
         (r (ash x (- (+ msb 9)))))
    (logand (logxor r msb) 255)))

(defun %uwl-bytes (thunk)
  (funcall thunk)
  (min-allocated-bytes-logged thunk 3))

(defun %uwl-run-read (n)
  (declare (fixnum n))
  (let ((s 0))
    (declare (fixnum s))
    (dotimes (k n) (setq s (logxor s (the fixnum (%uwl-read (logand k 63))))))
    s))

(defun %uwl-run-lane (n)
  (declare (fixnum n))
  (let ((s 0))
    (declare (fixnum s))
    (dotimes (k n) (setq s (logxor s (the fixnum (%uwl-lane (+ 12345 (* (logand k 1023) 7919)) (logand k 63))))))
    s))

(defun %uwl-run-msb (n)
  (declare (fixnum n))
  (let ((s 0))
    (declare (fixnum s))
    (dotimes (k n) (setq s (logxor s (the fixnum (%uwl-msb (ldb (byte 64 0) (logior #x8000000000000000 (* k 104729))))))))
    s))

(deftest u64-word-lane.table-read-values
  (loop for i from 0 below 64
        always (= (%uwl-read i)
                  (logand (logxor (aref *%uwl-table* i) 5) 255)))
  t)

(deftest u64-word-lane.normalise-multiply-values
  (loop for m in (list 1 2 3 255 12345 #xFFFFFFFF #x100000000 #x7FFFFFFFFFFFFFFF #x8000000000000000
                       #xFFFFFFFFFFFFFFFF #xE596B7B0C643C719)
        always (loop for i from 0 below 64 by 7
                     always (= (%uwl-lane m i) (%uwl-lane-reference m i))))
  t)

(deftest u64-word-lane.one-bit-extract-values
  (loop for x in (list 0 1 #x7FFFFFFFFFFFFFFF #x8000000000000000 #xFFFFFFFFFFFFFFFF #xE596B7B0C643C719
                       #x123456789ABCDEF)
        always (= (%uwl-msb x) (%uwl-msb-reference x)))
  t)

(deftest-compiled-only u64-word-lane.table-read-no-bignum
  (< (%uwl-bytes (lambda () (%uwl-run-read 4000))) 20000)
  t)

(deftest-compiled-only u64-word-lane.normalise-multiply-no-bignum
  (< (%uwl-bytes (lambda () (%uwl-run-lane 4000))) 20000)
  t)

(deftest-compiled-only u64-word-lane.one-bit-extract-no-bignum
  (< (%uwl-bytes (lambda () (%uwl-run-msb 4000))) 20000)
  t)
