;;; (LDB (BYTE SIZE POS) X) of a bignum for SIZE up to 62 is read from the limbs that hold the field, with
;;; no shifted and masked bignums, and answers what the definition (logand (ash X (- POS)) (1- (ash 1 SIZE)))
;;; answers, for positive and negative numbers at the fixnum / bignum / limb boundaries. ISQRT of a bignum
;;; is the largest R with R*R <= N, from the boundaries and from many random numbers.

(defvar *bli-seed* 123456789)
(defun bli-next () (setf *bli-seed* (mod (+ (* *bli-seed* 6364136223846793005) 1442695040888963407) (expt 2 64))))
(defun bli-random-bits (bits)
  (let ((x 0)) (loop while (< (integer-length x) bits) do (setf x (logior (ash x 64) (bli-next)))) (ldb (byte bits 0) x)))

(defparameter *bli-values*
  (let ((base (append (list 0 1 2 255 (1- (expt 2 62)) (expt 2 62) (1+ (expt 2 62)) (1- (expt 2 63)) (expt 2 63)
                            (1+ (expt 2 63)) (1- (expt 2 64)) (expt 2 64) (1+ (expt 2 64)) (expt 2 96) (1- (expt 2 96))
                            (1+ (expt 2 128)) (expt 2 200) (1- (expt 2 200)) (+ (expt 2 200) (expt 2 33)) (expt 3 400))
                      (loop for bits in '(70 100 128 129 255 521 1024 2100) collect (bli-random-bits bits)))))
    (remove-duplicates (append base (mapcar #'- base)))))

(defun bli-ref (size pos x) (logand (ash x (- pos)) (1- (ash 1 size))))

(defmacro def-ldb-literals (&rest combos)
  `(progn
     ,@(loop for (s p) in combos
             collect `(defun ,(intern (format nil "BLI-L-~d-~d" s p)) (x) (ldb (byte ,s ,p) x)))
     (defparameter *bli-literal-fns*
       (list ,@(loop for (s p) in combos collect `(list ,s ,p (function ,(intern (format nil "BLI-L-~d-~d" s p)))))))))

(def-ldb-literals (1 1) (8 1) (8 7) (8 8) (8 31) (8 32) (8 33) (8 63) (8 64) (8 100) (8 200) (8 1000)
                  (16 24) (32 3) (32 32) (32 100) (53 11) (56 1) (56 64) (62 1) (62 31) (62 64) (62 300) (0 5))

(defun bli-var-pos-8 (x p) (ldb (byte 8 p) x))
(defun bli-var-pos-16 (x p) (ldb (byte 16 p) x))
(defun bli-var-pos-62 (x p) (ldb (byte 62 p) x))
(defun bli-var-all (x s p) (ldb (byte s p) x))

(deftest bignum-ldb-isqrt.literal-positions
  (let ((bad nil))
    (dolist (spec *bli-literal-fns*)
      (destructuring-bind (s p fn) spec
        (dolist (x *bli-values*)
          (unless (eql (funcall fn x) (bli-ref s p x)) (push (list s p x) bad)))))
    (length bad))
  0)

(deftest bignum-ldb-isqrt.variable-positions
  (let ((bad nil))
    (dolist (x *bli-values*)
      (dolist (p '(0 1 7 8 31 32 33 62 63 64 65 95 96 97 127 128 129 200 521 700 1000 2200 5000))
        (unless (and (eql (bli-var-pos-8 x p) (bli-ref 8 p x)) (eql (bli-var-pos-16 x p) (bli-ref 16 p x))
                     (eql (bli-var-pos-62 x p) (bli-ref 62 p x))
                     (every (lambda (s) (eql (bli-var-all x s p) (bli-ref s p x))) '(0 1 5 32 56 57 62 63 64 100)))
          (push (list x p) bad))))
    (length bad))
  0)

(deftest bignum-ldb-isqrt.fixnum-and-other-operands
  (list (bli-var-pos-8 #xABCD 4) (bli-var-pos-8 -1 100) (bli-var-pos-8 -256 4) (bli-var-pos-62 most-negative-fixnum 3)
        (handler-case (bli-var-pos-8 1.5 2) (error () :error)) (handler-case (bli-var-pos-8 nil 2) (error () :error))
        (ldb (byte 8 4) (expt 2 70)) (ldb (byte 8 62) (expt 2 70)) (ldb (byte 8 70) (expt 2 70)))
  (#xBC 255 240 #.(ldb (byte 62 3) most-negative-fixnum) :error :error 0 #.(ldb (byte 8 62) (expt 2 70)) 1))

(defvar *bli-big* (+ (expt 3 330) 1234567))
(defun bli-loop (n) (let ((s 0)) (declare (fixnum s)) (dotimes (i n s) (setq s (logxor s (bli-var-pos-8 *bli-big* (mod (* i 8) 480)))))))

(deftest-compiled-only bignum-ldb-isqrt.ldb-allocation
  (progn (bli-loop 100)
         ;; two shifted and masked bignums, 110 bytes and more an operation, before; none now
         (< (min-allocated-bytes (lambda () (bli-loop 1000))) 8000))
  t)

(defun bli-isqrt-ok (n) (let ((r (isqrt n))) (and (<= (* r r) n) (< n (* (1+ r) (1+ r))))))

(deftest bignum-ldb-isqrt.isqrt-boundaries
  (let ((bad nil))
    (dolist (k '(1 2 3 31 32 33 61 62 63 64 65 66 100 127 128 129 255 256 257 511 512 1000 1023 1024 1025 2047 2048 2049 4095 4096))
      (dolist (n (list (1- (expt 2 k)) (expt 2 k) (1+ (expt 2 k))))
        (unless (bli-isqrt-ok n) (push n bad)))
      (let ((s (expt 2 (ceiling k 2))))
        (dolist (n (list (1- (* s s)) (* s s) (1+ (* s s)) (1- (* (1+ s) (1+ s))) (* (1+ s) (1+ s))))
          (unless (bli-isqrt-ok n) (push n bad)))))
    (length bad))
  0)

(deftest bignum-ldb-isqrt.isqrt-random
  (let ((bad nil))
    (dotimes (i 600)
      (let* ((bits (+ 60 (mod (* i 7) 4200))) (n (bli-random-bits bits)) (s (bli-random-bits (max 1 (floor bits 2)))))
        (dolist (v (list n (* s s) (1- (* s s)) (1+ (* s s)) (+ (* s s) s) (+ (* s s) (* 2 s))))
          (when (and (>= v 0) (not (bli-isqrt-ok v))) (push v bad)))))
    (length bad))
  0)

(deftest bignum-ldb-isqrt.isqrt-known
  (list (isqrt (expt 10 40)) (isqrt (1- (expt 10 40))) (isqrt (expt 2 127)) (isqrt (expt 2 128)) (isqrt (expt 3 101))
        (isqrt (1- (expt 2 64))) (isqrt (expt 2 64)) (isqrt (1+ (expt 2 64))) (isqrt (* 123456789123456789 123456789123456789)))
  (#.(expt 10 20) 99999999999999999999 13043817825332782212 #.(expt 2 64) 1243435789333745207971490
   4294967295 4294967296 4294967296 123456789123456789))
