;;; (+ A B), (- A B) and (* A B) of two reads of structure slots declared to hold an integer are computed on the
;;; raw int64 values (the promoting AddFixnum / SubtractFixnum / MultiplyFixnum), not by boxing both slots and
;;; calling the generic arithmetic. A result that no longer fits an int64 is a bignum, as before.

(defstruct (sfa (:constructor make-sfa (x y)))
  (x 0 :type fixnum) (y 0 :type fixnum))
(defstruct (sfa-u (:constructor make-sfa-u (a b)))
  (a 0 :type (unsigned-byte 32)) (b 0 :type (unsigned-byte 32)))
(defstruct (sfa-g (:constructor make-sfa-g (x y))) x y)
(defstruct (sfa-base (:conc-name sb-)) (n 0 :type fixnum))
(defstruct (sfa-kid (:include sfa-base) (:conc-name sk-)) (m 0 :type fixnum))

(defun sfa-plus (p) (+ (sfa-x p) (sfa-y p)))
(defun sfa-minus (p) (- (sfa-x p) (sfa-y p)))
(defun sfa-times (p) (* (sfa-x p) (sfa-y p)))
(defun sfa-gt (p) (if (> (+ (sfa-x p) (sfa-y p)) 100) :big :small))
(defun sfa-incf (p) (let ((s 0)) (declare (fixnum s)) (incf s (+ (sfa-x p) (sfa-y p))) s))
(defun sfa-u-plus (p) (+ (sfa-u-a p) (sfa-u-b p)))
(defun sfa-g-plus (p) (+ (sfa-g-x p) (sfa-g-y p)))
(defun sfa-kid-plus (k) (+ (sb-n k) (sk-m k)))

(deftest struct-slot-fixnum-arith.values
  (let ((p (make-sfa 30 12)))
    (list (sfa-plus p) (sfa-minus p) (sfa-times p) (sfa-gt p) (sfa-gt (make-sfa 90 11)) (sfa-incf p)
          (sfa-u-plus (make-sfa-u 4294967295 4294967295))
          (sfa-g-plus (make-sfa-g 1 2.5)) (sfa-kid-plus (make-sfa-kid :n 5 :m 7))))
  (42 18 360 :small :big 42 8589934590 3.5 12))

(deftest struct-slot-fixnum-arith.overflow-promotes-to-a-bignum
  (let ((big (make-sfa most-positive-fixnum most-positive-fixnum))
        (neg (make-sfa most-negative-fixnum most-negative-fixnum)))
    (list (sfa-plus big) (sfa-minus neg) (sfa-times big) (sfa-plus neg)
          (typep (sfa-plus big) 'bignum) (sfa-gt big)
          (= (sfa-plus big) (* 2 most-positive-fixnum))))
  (#.(* 2 most-positive-fixnum) 0 #.(* most-positive-fixnum most-positive-fixnum) #.(* 2 most-negative-fixnum)
   t :big t))

(deftest struct-slot-fixnum-arith.wrong-object-is-a-type-error
  (handler-case (sfa-plus (make-sfa-g 1 2)) (type-error () :type-error))
  :type-error)

(defun sfa-sil-of (name)
  (let ((dotcl:*save-sil* t))
    (eval `(defun ,name (p) (+ (sfa-x p) (sfa-y p))))
    (with-output-to-string (*standard-output*) (disassemble name))))

(deftest struct-slot-fixnum-arith.sil-adds-raw-slots
  (let ((s (sfa-sil-of 'sfa-sil-probe)))
    ;; An interpreting or emit-free run keeps no SIL to read: nothing to look at there.
    (if (null (search "; disassembly for" s))
        (list t t)
        (list (and (search "Runtime.AddFixnum" s) t)
              (null (search "StructRefITMasked" s)))))
  (t t))
