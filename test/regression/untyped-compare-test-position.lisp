;;; An untyped numeric comparison in a test position (IF / WHEN / UNLESS / COND / AND / OR / NOT)
;;; answers a bool without a call for two fixnums, and falls to the general comparison for anything
;;; else. The answers must be CLHS's for every mix: fixnum limits, bignums, ratios, single and
;;; double floats together, NaN and the infinities, more than two arguments, and a non-number as a
;;; type error.

(defun %utc-lt (a b) (if (< a b) :y :n))
(defun %utc-le (a b) (if (<= a b) :y :n))
(defun %utc-gt (a b) (if (> a b) :y :n))
(defun %utc-ge (a b) (if (>= a b) :y :n))
(defun %utc-eq (a b) (if (= a b) :y :n))
(defun %utc-all (a b) (list (%utc-lt a b) (%utc-le a b) (%utc-gt a b) (%utc-ge a b) (%utc-eq a b)))

(defun %utc-when (a b) (when (<= a b) :ran))
(defun %utc-unless (a b) (unless (< a b) :ran))
(defun %utc-cond (a b) (cond ((> a b) :gt) ((= a b) :eq) (t :lt)))
(defun %utc-and-or (a b c) (list (and (< a b) (< b c)) (or (> a b) (= b c)) (not (>= a b))))
(defun %utc-chain (a b c) (list (if (< a b c) :y :n) (if (<= a b c) :y :n) (if (> a b c) :y :n)
                                (if (>= a b c) :y :n) (if (= a b c) :y :n)))

(defun %utc-error (thunk) (handler-case (funcall thunk) (type-error () :type-error)))

(deftest untyped-compare-test-position.fixnums
  (list (%utc-all 3 5) (%utc-all 5 5) (%utc-all 5 3) (%utc-all -1 0)
        (%utc-all most-positive-fixnum most-negative-fixnum)
        (%utc-all most-negative-fixnum most-negative-fixnum))
  ((:y :y :n :n :n) (:n :y :n :y :y) (:n :n :y :y :n) (:y :y :n :n :n)
   (:n :n :y :y :n) (:n :y :n :y :y)))

(deftest untyped-compare-test-position.bignums-and-ratios
  (list (%utc-all (1+ most-positive-fixnum) most-positive-fixnum)
        (%utc-all (1- most-negative-fixnum) most-negative-fixnum)
        (%utc-all (expt 10 30) (expt 10 30))
        (%utc-all 1/3 1/2) (%utc-all 1/2 1/2) (%utc-all 2 5/2) (%utc-all 7/2 3)
        (%utc-all (expt 10 30) 1/3))
  ((:n :n :y :y :n) (:y :y :n :n :n) (:n :y :n :y :y)
   (:y :y :n :n :n) (:n :y :n :y :y) (:y :y :n :n :n) (:n :n :y :y :n)
   (:n :n :y :y :n)))

(deftest untyped-compare-test-position.floats-mixed
  (list (%utc-all 1 1.5) (%utc-all 2 1.5d0) (%utc-all 1.5 1.5d0) (%utc-all 3 3.0) (%utc-all 1/2 0.5d0)
        (%utc-all (expt 10 30) 1d30) (%utc-all 1.0f0 1.0d0))
  ((:y :y :n :n :n) (:n :n :y :y :n) (:n :y :n :y :y) (:n :y :n :y :y) (:n :y :n :y :y)
   (:y :y :n :n :n) (:n :y :n :y :y)))

(deftest untyped-compare-test-position.infinities
  (let ((inf dotcl:double-float-positive-infinity) (-inf dotcl:double-float-negative-infinity))
    (list (%utc-all 1 inf) (%utc-all -1 -inf) (%utc-all inf inf) (%utc-all 1d300 inf)))
  ((:y :y :n :n :n) (:n :n :y :y :n) (:n :y :n :y :y) (:y :y :n :n :n)))

(deftest untyped-compare-test-position.nan-is-never-ordered
  (let ((nan (- dotcl:double-float-positive-infinity dotcl:double-float-positive-infinity)))
    (list (%utc-all nan 1) (%utc-all 1 nan) (%utc-all nan nan)))
  ((:n :n :n :n :n) (:n :n :n :n :n) (:n :n :n :n :n)))

(deftest untyped-compare-test-position.every-test-form
  (list (%utc-when 1 2) (%utc-when 2 1) (%utc-unless 1 2) (%utc-unless 2 1)
        (%utc-cond 5 3) (%utc-cond 3 3) (%utc-cond 1 3)
        (%utc-and-or 1 2 3) (%utc-and-or 3 2 2) (%utc-and-or most-negative-fixnum 0 (expt 10 30)))
  (:ran nil nil :ran :gt :eq :lt
   (t nil t) (nil t nil) (t nil t)))

(deftest untyped-compare-test-position.more-than-two-arguments
  (list (%utc-chain 1 2 3) (%utc-chain 1 1 2) (%utc-chain 3 2 1) (%utc-chain 3 3 2) (%utc-chain 2 2 2)
        (%utc-chain 1 1/2 (expt 10 30)))
  ((:y :y :n :n :n) (:n :y :n :n :n) (:n :n :y :y :n) (:n :n :n :y :n) (:n :y :n :y :y)
   (:n :n :n :n :n)))

(deftest untyped-compare-test-position.non-numbers-are-type-errors
  (list (%utc-error (lambda () (%utc-lt 1 'a)))
        (%utc-error (lambda () (%utc-le "x" 1)))
        (%utc-error (lambda () (%utc-gt nil 2)))
        (%utc-error (lambda () (%utc-ge 1 (list 1))))
        (%utc-error (lambda () (%utc-eq #\a 1)))
        (%utc-error (lambda () (%utc-lt #c(1 2) 1))))
  (:type-error :type-error :type-error :type-error :type-error :type-error))
