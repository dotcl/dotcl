;;; LOGAND / LOGIOR / LOGXOR / ASH / LDB on integers of up to 64 bits, around the edges where a value stops being
;;; a fixnum (2^63) and where it stops fitting 64 bits (2^64). Each result is checked against an identity that
;;; uses only addition, subtraction, FLOOR and MOD.

(defparameter *bu-edges*
  (let ((l nil))
    (dolist (b '(0 1 31 32 33 62 63 64))
      (dolist (d '(-2 -1 0 1 2))
        (let ((v (+ (expt 2 b) d))) (when (>= v 0) (push v l)))))
    (push (1- (expt 2 64)) l) (push (expt 2 64) l) (push (1+ (expt 2 64)) l)
    (push #x5555555555555555 l) (push #xAAAAAAAAAAAAAAAA l) (push #xFFFFFFFF00000000 l) (push #x00000000FFFFFFFF l)
    (remove-duplicates l)))

(defvar *bu-mask* (1- (expt 2 64)))

(defun bu-failures ()
  (let ((bad nil))
    (dolist (a *bu-edges*)
      (dolist (b *bu-edges*)
        (let ((x (logxor a b)) (o (logior a b)) (n (logand a b)))
          (unless (and (= (+ n o) (+ a b)) (= x (- o n)) (<= 0 n) (<= n (min a b)) (>= o (max a b)))
            (push (list :ops a b x o n) bad)))))
    (dolist (a *bu-edges*)
      (dolist (k '(0 1 2 7 31 32 33 62 63 64 65 100))
        (unless (= (ash a (- k)) (floor a (expt 2 k))) (push (list :ash-right a k) bad))
        (unless (= (ash a k) (* a (expt 2 k))) (push (list :ash-left a k) bad))
        (unless (= (ldb (byte 64 0) (ash a k)) (mod (* a (expt 2 k)) (expt 2 64))) (push (list :ldb-shifted a k) bad)))
      (unless (= (ldb (byte 64 0) a) (mod a (expt 2 64))) (push (list :ldb a) bad))
      (unless (= (logand a *bu-mask*) (mod a (expt 2 64))) (push (list :mask a) bad))
      (unless (= (logand *bu-mask* a) (mod a (expt 2 64))) (push (list :mask2 a) bad))
      (let ((neg (- a)))
        (unless (= (logand neg *bu-mask*) (mod neg (expt 2 64))) (push (list :mask-neg a) bad))
        (unless (= (ldb (byte 64 0) neg) (mod neg (expt 2 64))) (push (list :ldb-neg a) bad))
        (dolist (b '(0 1 #x8000000000000000 #xFFFFFFFFFFFFFFFF))
          (unless (= (+ (logand neg b) (logxor neg b) (logand neg b)) (+ (logior neg b) (logand neg b)))
            (push (list :neg-ops a b) bad)))))
    bad))

(deftest bignum-u64-bitops.identities (bu-failures) nil)

(defun bu-rot (x r)
  (declare (type (integer 0 63) r))
  (logior (ldb (byte 64 0) (ash x r)) (ash x (- r 64))))

(deftest bignum-u64-bitops.rotate-and-wrap
  (list (bu-rot 1 63) (bu-rot #x8000000000000000 1) (bu-rot #xFFFFFFFFFFFFFFFF 17)
        (bu-rot #x0123456789ABCDEF 8) (bu-rot 0 5)
        (logand (+ #xFFFFFFFF 1) #xFFFFFFFF) (ldb (byte 32 0) (+ #xFFFFFFFF 1))
        (ldb (byte 64 0) (+ #xFFFFFFFFFFFFFFFF 1)) (ldb (byte 64 0) (- 0 1))
        (logxor #xFFFFFFFFFFFFFFFF #x8000000000000000) (logior #x8000000000000000 1)
        (ash #xFFFFFFFFFFFFFFFF -63) (ash #xFFFFFFFFFFFFFFFF -64) (ash #x8000000000000000 -63))
  (#x8000000000000000 1 #xFFFFFFFFFFFFFFFF #x23456789ABCDEF01 0 0 0 0 #xFFFFFFFFFFFFFFFF
   #x7FFFFFFFFFFFFFFF #x8000000000000001 1 0 1))

(defun bu-xorshift (n)
  (let ((x 88172645463325252))
    (dotimes (i n x)
      (setq x (logxor x (ldb (byte 64 0) (ash x 13))))
      (setq x (logxor x (ash x -7)))
      (setq x (logxor x (ldb (byte 64 0) (ash x 17)))))))

(deftest bignum-u64-bitops.xorshift-sequence
  (list (bu-xorshift 1) (bu-xorshift 2) (bu-xorshift 1000))
  (#.(let ((x 88172645463325252))
                                     (dotimes (i 1 x)
                                       (setq x (logxor x (mod (* x 8192) (expt 2 64))))
                                       (setq x (logxor x (floor x 128)))
                                       (setq x (logxor x (mod (* x 131072) (expt 2 64))))))
   #.(let ((x 88172645463325252))
                                     (dotimes (i 2 x)
                                       (setq x (logxor x (mod (* x 8192) (expt 2 64))))
                                       (setq x (logxor x (floor x 128)))
                                       (setq x (logxor x (mod (* x 131072) (expt 2 64))))))
   #.(let ((x 88172645463325252))
                                     (dotimes (i 1000 x)
                                       (setq x (logxor x (mod (* x 8192) (expt 2 64))))
                                       (setq x (logxor x (floor x 128)))
                                       (setq x (logxor x (mod (* x 131072) (expt 2 64))))))))
