;;; INTEGER-LENGTH and LOGCOUNT of an (unsigned-byte 64) array element or local are computed on
;;; the raw word: no bignum is made for a value of 2^63 or more, and the shift count built from
;;; them (the clz of Eisel-Lemire) stays in the lane.

(defun %uil-sum (xs n)
  (declare (type (simple-array (unsigned-byte 64) (*)) xs) (fixnum n))
  (let ((a 0))
    (declare (fixnum a))
    (dotimes (i n) (incf a (integer-length (aref xs (mod i (length xs)))))
      )
    a))

(defun %uil-count (xs n)
  (declare (type (simple-array (unsigned-byte 64) (*)) xs) (fixnum n))
  (let ((a 0))
    (declare (fixnum a))
    (dotimes (i n) (incf a (logcount (aref xs (mod i (length xs))))))
    a))

(defun %uil-shift (xs n)
  (declare (type (simple-array (unsigned-byte 64) (*)) xs) (fixnum n))
  (let ((a 0))
    (declare (type (unsigned-byte 64) a))
    (dotimes (i n)
      (let ((x (aref xs (mod i (length xs)))))
        (declare (type (unsigned-byte 64) x))
        (setq a (ldb (byte 64 0) (+ a (ldb (byte 64 0) (ash x (logand (- 64 (integer-length x)) 63))))))))
    a))

(defvar *%uil-xs*
  (let ((v (make-array 6 :element-type '(unsigned-byte 64))))
    (setf (aref v 0) 0 (aref v 1) 1 (aref v 2) (ash 1 63) (aref v 3) (1- (ash 1 64))
          (aref v 4) (1- (ash 1 62)) (aref v 5) #x8000000000000001)
    v))

(deftest u64-integer-length.values
  (list (%uil-sum *%uil-xs* 6) (%uil-count *%uil-xs* 6)
        (loop for x across *%uil-xs* collect (integer-length x))
        (loop for x across *%uil-xs* collect (logcount x))
        (%uil-shift *%uil-xs* 6))
  (;; 0 + 1 + 64 + 64 + 62 + 64
   255 ;; 0 + 1 + 1 + 64 + 62 + 2
   130
   (0 1 64 64 62 64) (0 1 1 64 62 2)
   ;; the shifted words (x << clz): 0, 2^63, 2^63, 2^64-1, (2^62-1)<<2, 2^63+1 << 0 .. summed mod 2^64
   #.(let ((s 0))
       (dolist (x (list 0 1 (ash 1 63) (1- (ash 1 64)) (1- (ash 1 62)) #x8000000000000001) s)
         (setq s (ldb (byte 64 0) (+ s (ldb (byte 64 0) (ash x (logand (- 64 (integer-length x)) 63))))))))))

(deftest-compiled-only u64-integer-length.no-bignum
  (progn
    (%uil-sum *%uil-xs* 100) (%uil-count *%uil-xs* 100) (%uil-shift *%uil-xs* 100)
    (< (min-allocated-bytes-logged
        (lambda () (%uil-sum *%uil-xs* 100000) (%uil-count *%uil-xs* 100000) (%uil-shift *%uil-xs* 100000)))
       2000))
  t)
