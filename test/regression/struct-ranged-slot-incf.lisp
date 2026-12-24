;;; INCF / DECF of a structure slot declared a bounded integer type (not FIXNUM) holds the sum as a
;;; raw int64; the slot's own range check still decides what is stored.

(defstruct (rsi (:constructor make-rsi))
  (u 0 :type (unsigned-byte 32)) (b 0 :type (unsigned-byte 8)) (s 0 :type (signed-byte 16))
  (r 5 :type (integer 5 20)) (any 0))

(defun %rsi-incf-u (x n) (declare (type rsi x)) (incf (rsi-u x) n))
(defun %rsi-incf-u1 (x) (declare (type rsi x)) (incf (rsi-u x)))
(defun %rsi-decf-b (x) (declare (type rsi x)) (decf (rsi-b x)))
(defun %rsi-incf-s (x d) (declare (type rsi x) (fixnum d)) (incf (rsi-s x) d))
(defun %rsi-incf-r (x) (declare (type rsi x)) (incf (rsi-r x) 3))

(deftest struct-ranged-slot-incf.value-and-store
  (let ((x (make-rsi :u 7)))
    (list (%rsi-incf-u1 x) (rsi-u x) (%rsi-incf-u x 1000) (rsi-u x)))
  (8 8 1008 1008))

(deftest struct-ranged-slot-incf.upper-bound
  (let ((x (make-rsi :u 4294967295)))
    (list (handler-case (%rsi-incf-u1 x) (type-error () :type-error)) (rsi-u x)))
  (:type-error 4294967295))

(deftest struct-ranged-slot-incf.lower-bound
  (let ((x (make-rsi)))
    (list (handler-case (%rsi-decf-b x) (type-error () :type-error)) (rsi-b x)))
  (:type-error 0))

(deftest struct-ranged-slot-incf.signed
  (let ((x (make-rsi :s 32760)))
    (list (%rsi-incf-s x 7) (handler-case (%rsi-incf-s x 1) (type-error () :type-error)) (rsi-s x)))
  (32767 :type-error 32767))

(deftest struct-ranged-slot-incf.integer-range
  (let ((x (make-rsi :r 18)))
    (list (handler-case (%rsi-incf-r x) (type-error () :type-error)) (rsi-r x)))
  (:type-error 18))

(deftest struct-ranged-slot-incf.untyped-and-big-delta
  (let ((x (make-rsi)))
    (list (incf (rsi-any x) (expt 10 30)) (handler-case (incf (rsi-u x) (expt 10 30)) (type-error () :type-error))))
  (1000000000000000000000000000000 :type-error))
