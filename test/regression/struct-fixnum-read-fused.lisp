;;; A structure slot declared FIXNUM, read where the context wants a machine integer (arithmetic, comparison):
;;; the type test and the read are one call. The answers are those of SBCL.

(defstruct (sfr-ev (:constructor make-sfr-ev (time id kind))) (time 0 :type fixnum) (id 0 :type fixnum) kind)
(defstruct (sfr-sub (:include sfr-ev) (:constructor make-sfr-sub (time id kind extra))) (extra 0 :type fixnum))
(defstruct (sfr-c (:conc-name sc-) (:constructor make-sfr-c (a b))) (a 0 :type fixnum) (b 0 :type fixnum :read-only t))
(defstruct (sfr-other (:constructor make-sfr-other (time))) (time 0 :type fixnum))

(defun sfr-sum (e) (declare (type sfr-ev e)) (+ (sfr-ev-time e) (sfr-ev-id e)))
(defun sfr-sum-untyped (e) (+ (sfr-ev-time e) (sfr-ev-id e)))
(defun sfr-less (a b) (< (sfr-ev-time a) (sfr-ev-time b)))
(defun sfr-conc (c) (- (sc-a c) (sc-b c)))
(defun sfr-total (v) (declare (simple-vector v)) (let ((s 0)) (dotimes (i (length v) s) (incf s (sfr-ev-time (svref v i))))))

(deftest struct-fixnum-read-fused.plain
  (list (sfr-sum (make-sfr-ev 3 4 :a)) (sfr-sum-untyped (make-sfr-ev 30 40 :a)) (sfr-less (make-sfr-ev 1 0 nil) (make-sfr-ev 2 0 nil))
        (sfr-less (make-sfr-ev 2 0 nil) (make-sfr-ev 1 0 nil)))
  (7 70 t nil))

(deftest struct-fixnum-read-fused.subtype-inherits-the-slot
  (list (sfr-sum (make-sfr-sub 5 6 :a 7)) (sfr-sum-untyped (make-sfr-sub 50 60 :a 7))
        (sfr-less (make-sfr-sub 1 0 nil 0) (make-sfr-ev 2 0 nil)) (sfr-ev-time (make-sfr-sub 9 0 nil 0)))
  (11 110 t 9))

(deftest struct-fixnum-read-fused.conc-name-and-read-only
  (list (sfr-conc (make-sfr-c 10 4)) (sc-b (make-sfr-c 1 2))
        (let ((c (make-sfr-c 1 2))) (setf (sc-a c) 100) (sfr-conc c)))
  (6 2 98))

(deftest struct-fixnum-read-fused.wrong-object-signals-a-type-error
  (list (handler-case (sfr-sum-untyped (make-sfr-other 1)) (type-error () :type-error))
        (handler-case (sfr-sum-untyped 5) (type-error () :type-error))
        (handler-case (sfr-sum-untyped nil) (type-error () :type-error))
        (handler-case (sfr-less (make-sfr-ev 1 1 nil) "x") (type-error () :type-error))
        (handler-case (sfr-conc (make-sfr-ev 1 1 nil)) (type-error () :type-error)))
  (:type-error :type-error :type-error :type-error :type-error))

(deftest struct-fixnum-read-fused.fixnum-boundaries
  (list (sfr-sum (make-sfr-ev most-positive-fixnum 0 nil)) (sfr-sum (make-sfr-ev most-negative-fixnum 0 nil))
        (sfr-sum (make-sfr-ev (ash 1 40) (- (ash 1 40)) nil))
        (handler-case (make-sfr-ev (1+ most-positive-fixnum) 0 nil) (type-error () :type-error)))
  (#.most-positive-fixnum #.most-negative-fixnum 0 :type-error))

(deftest struct-fixnum-read-fused.setf-then-read
  (let ((e (make-sfr-ev 1 2 nil)))
    (setf (sfr-ev-time e) 40)
    (incf (sfr-ev-id e) 5)
    (list (sfr-sum e) (handler-case (progn (setf (sfr-ev-time e) 1.5) :stored) (type-error () :type-error))))
  (47 :type-error))

(deftest struct-fixnum-read-fused.loop-over-a-vector
  (let ((v (make-array 5)))
    (dotimes (i 5) (setf (svref v i) (if (evenp i) (make-sfr-ev (* i 10) 0 nil) (make-sfr-sub (* i 10) 0 nil 1))))
    (sfr-total v))
  100)

(deftest struct-fixnum-read-fused.same-definition-evaluated-again
  (let ((e (make-sfr-ev 8 9 nil)))
    (eval '(defstruct (sfr-ev (:constructor make-sfr-ev (time id kind))) (time 0 :type fixnum) (id 0 :type fixnum) kind))
    (list (sfr-sum e) (sfr-sum (make-sfr-ev 1 1 nil))))
  (17 2))
