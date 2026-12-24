;;; A rational is above or below an infinity whatever its size. A bignum past the double range was
;;; turned into an infinity of its own and found EQUAL to one: (= (expt 10 400) inf) was true and
;;; (< (expt 10 400) inf) false. Every comparison of a rational with an infinity is checked here, in the
;;; value position and in a test position, with the near cases that already worked.

(defun %bic-values (a b) (list (< a b) (<= a b) (> a b) (>= a b) (= a b) (/= a b)))
(defun %bic-test (a b)
  (list (if (< a b) :y :n) (if (<= a b) :y :n) (if (> a b) :y :n) (if (>= a b) :y :n) (if (= a b) :y :n)))

(defvar *bic-big* (expt 10 400))
(defvar *bic-inf* dotcl:double-float-positive-infinity)
(defvar *bic-ninf* dotcl:double-float-negative-infinity)

(deftest bignum-infinity-compare.positive-infinity
  (list (%bic-values *bic-big* *bic-inf*) (%bic-values *bic-inf* *bic-big*))
  ((t t nil nil nil t) (nil nil t t nil t)))

(deftest bignum-infinity-compare.negative-infinity
  (list (%bic-values (- *bic-big*) *bic-ninf*) (%bic-values *bic-ninf* (- *bic-big*)))
  ((nil nil t t nil t) (t t nil nil nil t)))

(deftest bignum-infinity-compare.test-position
  (list (%bic-test *bic-big* *bic-inf*) (%bic-test *bic-inf* *bic-big*)
        (%bic-test (- *bic-big*) *bic-ninf*) (%bic-test *bic-ninf* (- *bic-big*)))
  ((:y :y :n :n :n) (:n :n :y :y :n) (:n :n :y :y :n) (:y :y :n :n :n)))

(deftest bignum-infinity-compare.other-rationals-and-floats
  (list (%bic-values 1 *bic-inf*) (%bic-values 1/3 *bic-inf*) (%bic-values (- 1/3) *bic-ninf*)
        (%bic-values (expt 10 30) 1d30) (%bic-values (expt 10 400) 1d300) (%bic-values 1d300 (expt 10 400))
        (%bic-values *bic-inf* *bic-inf*) (%bic-values 1.5f0 *bic-inf*))
  ((t t nil nil nil t) (t t nil nil nil t) (nil nil t t nil t)
   (t t nil nil nil t) (nil nil t t nil t) (t t nil nil nil t)
   (nil t nil t t nil) (t t nil nil nil t)))

(deftest bignum-infinity-compare.sort-and-extremes
  (list (mapcar (lambda (x) (cond ((eql x *bic-inf*) :inf) ((eql x *bic-big*) :big) (t x)))
                (sort (list *bic-big* *bic-inf* 1d300 -1 (- *bic-big*)) #'<))
        (eql (max 1 *bic-inf*) *bic-inf*) (eql (min *bic-big* *bic-inf*) *bic-big*))
  ((#.(- (expt 10 400)) -1 1d300 :big :inf) t t))
