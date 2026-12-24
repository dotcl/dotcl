;;; DOTCL:FLOAT-NAN-P and DOTCL:FLOAT-INFINITY-P tell a NaN and an infinity from a float number, and
;;; DOTCL:WITH-FLOAT-TRAPS-MASKED runs its body (arithmetic in dotcl does not trap).

(deftest float-predicates.nan
  (list (dotcl:float-nan-p dotcl:double-float-nan)
        (dotcl:float-nan-p dotcl:single-float-nan)
        (dotcl:float-nan-p 1.5d0) (dotcl:float-nan-p 0.0f0) (dotcl:float-nan-p -0.0d0)
        (dotcl:float-nan-p dotcl:double-float-positive-infinity)
        (dotcl:float-nan-p most-positive-double-float))
  (t t nil nil nil nil nil))

(deftest float-predicates.infinity
  (list (dotcl:float-infinity-p dotcl:double-float-positive-infinity)
        (dotcl:float-infinity-p dotcl:double-float-negative-infinity)
        (dotcl:float-infinity-p dotcl:single-float-positive-infinity)
        (dotcl:float-infinity-p dotcl:single-float-negative-infinity)
        (dotcl:float-infinity-p dotcl:double-float-nan)
        (dotcl:float-infinity-p 1.5d0) (dotcl:float-infinity-p most-positive-single-float)
        (dotcl:float-infinity-p 0.0d0))
  (t t t t nil nil nil nil))

(deftest float-predicates.computed
  ;; values that come out of arithmetic
  (let ((zero (float 0 1d0)))
    (list (dotcl:float-infinity-p (/ 1d0 zero))
          (dotcl:float-nan-p (/ zero zero))
          (dotcl:float-nan-p (- dotcl:double-float-positive-infinity dotcl:double-float-positive-infinity))
          (dotcl:float-infinity-p (* most-positive-double-float 2d0))))
  (t t t t))

(deftest float-predicates.not-a-float
  (list (handler-case (dotcl:float-nan-p 1) (type-error () :type-error))
        (handler-case (dotcl:float-infinity-p 1/2) (type-error (c) (type-error-datum c)))
        (handler-case (dotcl:float-nan-p "x") (type-error () :type-error))
        (handler-case (dotcl:float-infinity-p nil) (type-error () :type-error)))
  (:type-error 1/2 :type-error :type-error))

(deftest float-predicates.with-float-traps-masked
  (list (dotcl:with-float-traps-masked (:overflow :invalid :divide-by-zero)
          (declare (optimize (speed 1)))
          (let ((zero (float 0 1d0))) (list (dotcl:float-infinity-p (/ 1d0 zero)) (dotcl:float-nan-p (/ zero zero)))))
        (multiple-value-list (dotcl:with-float-traps-masked () (values 1 2)))
        (dotcl:with-float-traps-masked (:inexact))
        (let ((n 0)) (dotcl:with-float-traps-masked (:overflow) (incf n) (incf n)) n))
  ((t t) (1 2) nil 2))
