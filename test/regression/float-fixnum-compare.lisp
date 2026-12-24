;;; The six numeric comparisons of a float with a fixnum: a double or single float against a fixnum of magnitude at
;;; most 2^53 is a comparison of two doubles (a double holds that fixnum exactly); a larger fixnum, a bignum and a
;;; ratio take the exact path. Zero signs, the 2^53 boundary, 2^62, huge doubles and the single-float widening
;;; give the answers SBCL gives.

(defun %cmpf (a b) (list (< a b) (> a b) (<= a b) (>= a b) (= a b) (/= a b)))

(deftest float-fixnum-compare.all-orders
  (let ((p53 (expt 2 53)))
   (list (%cmpf 0.5d0 1) (%cmpf 1 0.5d0) (%cmpf 1d0 1) (%cmpf 1 1d0) (%cmpf -0d0 0) (%cmpf 0 -0d0) (%cmpf 0d0 0) (%cmpf -1.5d0 -2) (%cmpf -2 -1.5d0)
         (%cmpf 100.0d0 100) (%cmpf 99.99999999d0 100) (%cmpf 100.00000001d0 100) (%cmpf 1.5f0 2) (%cmpf 2 1.5f0) (%cmpf 2.0f0 2) (%cmpf 2 2.0f0)
         (%cmpf (float p53 1d0) p53) (%cmpf p53 (float p53 1d0)) (%cmpf (float p53 1d0) (1+ p53)) (%cmpf (1+ p53) (float p53 1d0))
         (%cmpf (float p53 1d0) (1- p53)) (%cmpf (float (- p53) 1d0) (- p53)) (%cmpf (float (- p53) 1d0) (- 1 p53))
         (%cmpf 1d300 5) (%cmpf 5 1d300) (%cmpf -1d300 5) (%cmpf 5 -1d300) (%cmpf (float (expt 2 62) 1d0) (expt 2 62)) (%cmpf (expt 2 62) (float (expt 2 62) 1d0))
         (%cmpf (float (1+ (expt 2 62)) 1d0) (1+ (expt 2 62))) (%cmpf most-positive-double-float 5) (%cmpf (expt 10 400) 1d300) (%cmpf 1d300 (expt 10 400))
         (%cmpf 1/2 0.5d0) (%cmpf 0.5d0 1/2) (%cmpf 3 3.0f0) (%cmpf 16777217 16777216.0f0)))
  ((T NIL T NIL NIL T) (NIL T NIL T NIL T) (NIL NIL T T T NIL) (NIL NIL T T T NIL) (NIL NIL T T T NIL) (NIL NIL T T T NIL) (NIL NIL T T T NIL) (NIL T NIL T NIL T) (T NIL T NIL NIL T) (NIL NIL T T T NIL) (T NIL T NIL NIL T) (NIL T NIL T NIL T) (T NIL T NIL NIL T) (NIL T NIL T NIL T) (NIL NIL T T T NIL) (NIL NIL T T T NIL) (NIL NIL T T T NIL) (NIL NIL T T T NIL) (T NIL T NIL NIL T) (NIL T NIL T NIL T) (NIL T NIL T NIL T) (NIL NIL T T T NIL) (T NIL T NIL NIL T) (NIL T NIL T NIL T) (T NIL T NIL NIL T) (T NIL T NIL NIL T) (NIL T NIL T NIL T) (NIL NIL T T T NIL) (NIL NIL T T T NIL) (T NIL T NIL NIL T) (NIL T NIL T NIL T) (NIL T NIL T NIL T) (T NIL T NIL NIL T) (NIL NIL T T T NIL) (NIL NIL T T T NIL) (NIL NIL T T T NIL) (NIL T NIL T NIL T)) )

(deftest float-fixnum-compare.infinities-zero-signs-single-boundary
  ;; Infinities and signed zeros of doubles and singles against fixnums, and the 2^24 / 2^53 boundaries of a single
  ;; float. (A NaN against a fixnum is all-false here, an IEEE ordering SBCL does not give, so it is not in this
  ;; list; it is unchanged.)
  (let* ((inf (/ 1d0 0d0)) (ninf (- inf)) (sinf (/ 1f0 0f0)))
    (list (%cmpf inf 5) (%cmpf 5 inf) (%cmpf ninf 5) (%cmpf 5 ninf) (%cmpf inf (expt 2 62)) (%cmpf ninf (- (expt 2 62)))
          (%cmpf inf (expt 10 400)) (%cmpf (expt 10 400) inf) (%cmpf sinf 7) (%cmpf 7 sinf)
          (%cmpf -0d0 0) (%cmpf 0 -0d0) (%cmpf -0f0 0) (%cmpf 0 -0f0) (%cmpf 0d0 -0d0)
          (%cmpf 16777216f0 16777216) (%cmpf 16777217 16777216f0) (%cmpf 16777216f0 16777217)
          (%cmpf 9007199254740992f0 9007199254740992) (%cmpf 9007199254740993 9007199254740992f0)))
  ((NIL T NIL T NIL T) (T NIL T NIL NIL T) (T NIL T NIL NIL T) (NIL T NIL T NIL T) (NIL T NIL T NIL T) (T NIL T NIL NIL T) (NIL T NIL T NIL T) (T NIL T NIL NIL T) (NIL T NIL T NIL T) (T NIL T NIL NIL T) (NIL NIL T T T NIL) (NIL NIL T T T NIL) (NIL NIL T T T NIL) (NIL NIL T T T NIL) (NIL NIL T T T NIL) (NIL NIL T T T NIL) (NIL T NIL T NIL T) (T NIL T NIL NIL T) (NIL NIL T T T NIL) (NIL T NIL T NIL T)) )
