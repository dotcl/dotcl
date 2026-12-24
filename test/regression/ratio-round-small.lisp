;;; FLOOR, TRUNCATE, CEILING and ROUND of two rationals at least one of which is a ratio with small parts are
;;; computed on an Int128 (quotient and, when asked for, a reduced remainder). The answers must be those of the
;;; integer path: the quotient of the cross products, the remainder A - Q*B.

(defun %rrs-oracle (op a b)
  ;; both values from integer division of the cross products, the remainder from ratio arithmetic
  (let* ((n (* (numerator a) (denominator b)))
         (d (* (denominator a) (numerator b)))
         (q (ecase op
              (floor (values (floor n d)))
              (truncate (values (truncate n d)))
              (ceiling (values (ceiling n d)))
              (round (values (round n d))))))
    (list q (- a (* q b)))))

(defun %rrs-run (op a b)
  (multiple-value-list (ecase op
                         (floor (floor a b)) (truncate (truncate a b))
                         (ceiling (ceiling a b)) (round (round a b)))))

(defun %rrs-first (op a b)
  (ecase op
    (floor (values (floor a b))) (truncate (values (truncate a b)))
    (ceiling (values (ceiling a b))) (round (values (round a b)))))

(defvar *rrs-values*
  (let ((out nil)
        (m (1- (expt 2 62))))
    (dolist (n '(1 -1 2 -2 3 5 -5 7 -7 10 -17 100 355 -355 1000003))
      (dolist (d '(2 3 4 5 6 7 8 9 113 1000))
        (push (/ n d) out)))
    (dolist (x (list 0 1 -1 2 -2 3 7 -7 m (- m) (1- m) (expt 2 62) (1+ (expt 2 62)) most-positive-fixnum
                     most-negative-fixnum (expt 2 70)))
      (push x out))
    (push (/ m 3) out) (push (/ 2 m) out) (push (/ (- m) 7) out) (push (/ 5 (1- m)) out)
    (push (/ most-positive-fixnum 3) out) (push (/ 7 most-positive-fixnum) out)
    (push (/ (1+ (expt 2 62)) 3) out)
    (remove-duplicates out)))

(deftest ratio-round-small.agrees-with-the-integer-path
  (let ((bad nil))
    (dolist (op '(floor truncate ceiling round))
      (dolist (a *rrs-values*)
        (dolist (b *rrs-values*)
          (when (and (or (typep a 'ratio) (typep b 'ratio)) (not (zerop b)))
            (let ((got (%rrs-run op a b)) (want (%rrs-oracle op a b)))
              (unless (and (equal got want) (eql (%rrs-first op a b) (first want)))
                (push (list op a b got want) bad)))))))
    (length bad))
  0)

(deftest ratio-round-small.ties-and-signs
  (list (%rrs-run 'round 5/2 1) (%rrs-run 'round 7/2 1) (%rrs-run 'round -5/2 1) (%rrs-run 'round -7/2 1)
        (%rrs-run 'floor -7/2 1) (%rrs-run 'ceiling -7/2 1) (%rrs-run 'truncate -7/2 1)
        (%rrs-run 'round 1/2 1) (%rrs-run 'round -1/2 1) (%rrs-run 'round 3/2 1/2) (%rrs-run 'round 5/6 1/3))
  ((2 1/2) (4 -1/2) (-2 -1/2) (-4 1/2)
   (-4 1/2) (-3 -1/2) (-3 -1/2)
   (0 1/2) (0 -1/2) (3 0) (2 1/6)))

(deftest ratio-round-small.two-ratios-and-mixed-integers
  (list (%rrs-run 'floor 7/3 -2/5) (%rrs-run 'floor 1/3 1/6) (%rrs-run 'floor 7/2 2) (%rrs-run 'floor 7 3/2)
        (%rrs-run 'ceiling 7 3/2) (%rrs-run 'truncate -7 3/2) (%rrs-run 'round 7 3/2))
  ((-6 -1/15) (2 0) (1 3/2) (4 1) (5 -1/2) (-4 -1) (5 -1/2)))

(deftest ratio-round-small.floats-and-zero
  (list (multiple-value-list (floor 7/2 0.5)) (multiple-value-list (round 5/2 1.0))
        (multiple-value-list (truncate 7/2 1d0))
        (handler-case (floor 1/2 0) (division-by-zero () :zero))
        (handler-case (round 1/2 0) (division-by-zero () :zero))
        (handler-case (ceiling 3/7 0) (division-by-zero () :zero)))
  ((7 0.0) (2 0.5) (3 0.5d0) :zero :zero :zero))

(deftest ratio-round-small.limit-and-large-quotients
  ;; parts at and past 2^62, and quotients past a long, take the general path with the same answers
  (let ((a (/ most-positive-fixnum 3)) (b (/ 2 most-positive-fixnum)))
    (list (equal (%rrs-run 'floor a b) (%rrs-oracle 'floor a b))
          (typep (%rrs-first 'floor a b) 'bignum)
          (equal (%rrs-run 'round (/ (expt 2 62) 3) 1/7) (%rrs-oracle 'round (/ (expt 2 62) 3) 1/7))
          (%rrs-run 'floor (/ (1- (expt 2 62)) 3) 1)))
  (t t t (1537228672809129301 0)))
