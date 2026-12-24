;;; (ASH (+ A B) -K) of two exact fixnum variables is the sum of the shifted operands and the carry of their
;;; low bits, so the midpoint of a binary search stays on the int64 path. The value is the exact floor of
;;; (A + B) / 2^K at every boundary, including the sums that leave the fixnum range.

(setf dotcl:*save-sil* t)

(defun asm-sil (fn) (%flat-text (dotcl:function-sil fn)))

(defun asm-mid1 (lo hi) (declare (type fixnum lo hi)) (ash (+ lo hi) -1))
(defun asm-mid3 (lo hi) (declare (type fixnum lo hi)) (ash (+ lo hi) -3))
(defun asm-mid62 (lo hi) (declare (type fixnum lo hi)) (ash (+ lo hi) -62))
(defun asm-bound (lo hi) (declare (type fixnum lo hi)) (let ((m (ash (+ lo hi) -1))) (declare (type fixnum m)) m))
(defun asm-const (x) (declare (type fixnum x)) (ash (+ x 1000000007) -1))
(defun asm-two (a b) (declare (type fixnum a b)) (list (ash (+ a b) -1) (ash (+ a a) -2)))
(defun asm-gen (lo hi) (ash (+ lo hi) -1))
(defun asm-gen3 (lo hi) (ash (+ lo hi) -3))
(defun asm-gen62 (lo hi) (ash (+ lo hi) -62))

(defun asm-values ()
  (let ((vs (list 0 1 -1 2 -2 3 -3 5 -5 7 100 -100 (ash 1 31) (- (ash 1 31)) (ash 1 61) (- (ash 1 61))
                  (ash 1 62) (- (ash 1 62)) (1- (ash 1 62)) (1- (ash 1 63)) (- (ash 1 63)) (- 1 (ash 1 63))
                  (- (ash 1 63) 2) 123456789012345 -987654321098765)))
    vs))

(deftest ash-sum-midpoint.values-equal-the-generic-path
  (let ((bad nil) (vs (asm-values)))
    (dolist (a vs)
      (dolist (b vs)
        (unless (and (= (asm-mid1 a b) (asm-gen a b))
                     (= (asm-mid3 a b) (asm-gen3 a b))
                     (= (asm-mid62 a b) (asm-gen62 a b))
                     (= (asm-bound a b) (ash (+ a b) -1))
                     (equal (asm-two a b) (list (ash (+ a b) -1) (ash (+ a a) -2))))
          (push (list a b) bad))))
    bad)
  nil)

(deftest ash-sum-midpoint.named-cases
  (list (asm-mid1 most-positive-fixnum most-positive-fixnum) (asm-mid1 most-negative-fixnum most-negative-fixnum)
        (asm-mid1 most-positive-fixnum most-negative-fixnum) (asm-mid1 -5 2) (asm-mid1 5 2) (asm-mid1 -1 0)
        (asm-mid3 100 -3) (asm-mid62 most-positive-fixnum 1) (asm-const 1) (asm-const -2000000014)
        (asm-bound 0 1000))
  (#.(1- (ash 1 63)) #.(- (ash 1 63)) -1 -2 3 -1 12 2 500000004 -500000004 500))

(deftest-emitting-only ash-sum-midpoint.rewritten-only-for-fixnum-operands
  (let ((typed (asm-sil #'asm-mid1)) (generic (asm-sil #'asm-gen)))
    (list (and (search "(AND)" typed) t) (and (search "(AND)" generic) t)
          (and (search "(AND)" (asm-sil #'asm-const)) t)))
  (t nil t))

;;; Literal operands on either side, the same variable twice, shifts outside 1..62, and operands that are
;;; not variables or literals (they are read once and not rewritten).
(defun asm-lit-first (x) (declare (type fixnum x)) (ash (+ 1000000007 x) -1))
(defun asm-lit-big (x) (declare (type fixnum x)) (ash (+ x most-positive-fixnum) -1))
(defun asm-same (a) (declare (type fixnum a)) (list (ash (+ a a) -1) (ash (+ a a) -62)))
(defun asm-k0 (a b) (declare (type fixnum a b)) (ash (+ a b) 0))
(defun asm-k63 (a b) (declare (type fixnum a b)) (ash (+ a b) -63))
(defun asm-left (a b) (declare (type fixnum a b)) (ash (+ a b) 2))
(defun asm-effect (n hi) (declare (type fixnum n hi)) (let ((calls 0)) (declare (type fixnum calls)) (list (ash (+ (progn (incf calls) n) hi) -1) calls)))
(defun asm-effect2 (n hi) (declare (type fixnum n hi)) (let ((calls 0)) (declare (type fixnum calls)) (list (ash (+ (progn (incf calls) n) (progn (incf calls) hi)) -1) calls)))

(deftest ash-sum-midpoint.literals-same-variable-and-other-shifts
  (let ((vs (asm-values)) (bad nil))
    (dolist (a vs)
      (unless (and (= (asm-lit-first a) (ash (+ 1000000007 a) -1))
                   (= (asm-lit-big a) (ash (+ a most-positive-fixnum) -1))
                   (equal (asm-same a) (list (ash (+ a a) -1) (ash (+ a a) -62))))
        (push a bad))
      (dolist (b vs)
        (unless (and (= (asm-k0 a b) (+ a b)) (= (asm-k63 a b) (ash (+ a b) -63)) (= (asm-left a b) (ash (+ a b) 2)))
          (push (list a b) bad))))
    bad)
  nil)

(deftest ash-sum-midpoint.operands-with-effects-are-read-once
  (list (asm-effect 7 9) (asm-effect most-positive-fixnum most-positive-fixnum) (asm-effect -3 -4)
        (asm-effect2 7 9) (asm-effect2 most-negative-fixnum most-negative-fixnum))
  ((8 1) (#.(1- (ash 1 63)) 1) (-4 1) (8 2) (#.(- (ash 1 63)) 2)))

(deftest-emitting-only ash-sum-midpoint.expression-operands-are-not-rewritten
  (list (and (search "(AND)" (asm-sil #'asm-effect)) t) (and (search "(AND)" (asm-sil #'asm-k0)) t)
        (and (search "(AND)" (asm-sil #'asm-k63)) t) (and (search "(AND)" (asm-sil #'asm-lit-first)) t)
        (and (search "(AND)" (asm-sil #'asm-same)) t))
  (nil nil nil t t))
