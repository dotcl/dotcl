;;; A LET / LET* variable whose init is always an integer in [0, 2^64) but not a fixnum (an LDB / LOGAND of
;;; a u64 mask, an (unsigned-byte 64) element) and that nothing assigns takes a raw word slot, as if declared:
;;; the 128-bit product of Eisel-Lemire makes no bignum. An assigned or closure-assigned variable, a
;;; variable bound twice and an init of any other kind keep the generic slot and its values.

(declaim (inline %ulw-mulhi))
(defun %ulw-mulhi (x y)
  (declare (type (unsigned-byte 64) x y))
  (let* ((x0 (ldb (byte 32 0) x)) (x1 (ldb (byte 32 32) x)) (y0 (ldb (byte 32 0) y)) (y1 (ldb (byte 32 32) y))
         (w0 (ldb (byte 64 0) (* x0 y0)))
         (t0 (ldb (byte 64 0) (+ (* x1 y0) (ash w0 -32))))
         (w1 (ldb (byte 32 0) t0)) (w2 (ldb (byte 32 32) t0))
         (w1 (ldb (byte 64 0) (+ w1 (* x0 y1)))))
    (ldb (byte 64 0) (+ (* x1 y1) w2 (ash w1 -32)))))

(defun %ulw-loop (xs n)
  (declare (type (simple-array (unsigned-byte 64) (*)) xs) (fixnum n))
  (let ((a 0) (m (length xs)))
    (declare (type (unsigned-byte 64) a) (fixnum m))
    (dotimes (i n)
      (setq a (ldb (byte 64 0) (+ a (%ulw-mulhi (aref xs (mod i m)) (aref xs (mod (+ i 3) m)))))))
    a))

(defun %ulw-assigned (x)
  (let ((w (ldb (byte 64 0) (+ x 1))))
    (setq w (list :assigned w))
    w))

(defun %ulw-closure-assigned (x)
  (let* ((w (ldb (byte 64 0) (+ x 1)))
         (f (lambda () (setq w "from closure"))))
    (funcall f)
    w))

(defun %ulw-twice (x)
  (let* ((w (ldb (byte 32 0) x)) (w (list w)) (w (car w)))
    w))

(defun %ulw-other-init (x)
  (let ((w (+ x 1)) (z (ldb (byte 8 0) x)) (s (logand x 3.5d0)))
    (list w z s)))

(defun %ulw-error (x)
  (let ((w (ldb (byte 64 0) x))) w))

(deftest u64-let-word-inference.values
  (let ((big (1- (ash 1 64))))
    (list (%ulw-mulhi big big) (%ulw-mulhi (ash 1 63) 4) (%ulw-mulhi 12345 6789)
          (%ulw-assigned big) (%ulw-closure-assigned 5) (%ulw-twice big)
          (handler-case (%ulw-other-init 5) (error () :error))
          (%ulw-error (- (ash 1 64))) (%ulw-error (+ (ash 1 64) 7))))
  (#.(- (ash 1 64) 2) 2 0
   (:assigned 0) "from closure" #xFFFFFFFF
   :error
   0 7))

(deftest-compiled-only u64-let-word-inference.no-bignum
  (let ((xs (make-array 5 :element-type '(unsigned-byte 64))))
    (dotimes (i 5) (setf (aref xs i) (ldb (byte 64 0) (* (1+ i) #x9E3779B97F4A7C15))))
    (%ulw-loop xs 100)
    (< (min-allocated-bytes-logged (lambda () (%ulw-loop xs 100000))) 2000))
  t)

;; A u64 word handed to ordinary functions is boxed at each hand-over, so the variable is not given a raw
;; slot then: the allocation of this shape is that of the variable-free version, at most.
(declaim (notinline %ulw-sink %ulw-opaque))
(defun %ulw-sink (x) x)
(defun %ulw-opaque (x) x)

(defun %ulw-three-calls (a b)
  (declare (type (unsigned-byte 64) a b))
  (let ((w (ldb (byte 64 0) (+ a b))))
    (%ulw-sink w) (%ulw-sink w) (%ulw-sink w)))

(defun %ulw-three-calls-boxed (a b)
  (declare (type (unsigned-byte 64) a b))
  (let ((w (%ulw-opaque (ldb (byte 64 0) (+ a b)))))
    (%ulw-sink w) (%ulw-sink w) (%ulw-sink w)))

(defun %ulw-mixed (a b)
  (declare (type (unsigned-byte 64) a b))
  (let ((w (ldb (byte 64 0) (+ a b))))
    (+ (logand w 255) (%ulw-sink (logand (ash w -8) 255)))))

(defun %ulw-bytes (f n)
  (let ((a (- (ash 1 64) 5)) (b (- (ash 1 63) 9)))
    (funcall f a b)
    (/ (min-allocated-bytes-logged (lambda () (dotimes (i n) (funcall f a b)))) n 1.0)))

(deftest u64-let-word-inference.general-calls-do-not-box-more
  (list (%ulw-three-calls (- (ash 1 64) 5) (- (ash 1 63) 9))
        (%ulw-mixed (- (ash 1 64) 5) (- (ash 1 63) 9)))
  (#.(ldb (byte 64 0) (+ (- (ash 1 64) 5) (- (ash 1 63) 9)))
   #.(let ((w (ldb (byte 64 0) (+ (- (ash 1 64) 5) (- (ash 1 63) 9))))) (+ (logand w 255) (logand (ash w -8) 255)))))

(deftest-compiled-only u64-let-word-inference.three-calls-allocation
  (list (<= (%ulw-bytes #'%ulw-three-calls 20000) (%ulw-bytes #'%ulw-three-calls-boxed 20000)))
  (t))
