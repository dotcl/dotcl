;;; Two-argument double rounding quotients, values, multiple values and errors.

(defun %fqd-floor (x y)
  (declare (type double-float x y))
  (+ 0 (floor x y)))

(defun %fqd-truncate (x y)
  (declare (type double-float x y))
  (+ 0 (truncate x y)))

(defun %fqd-ceiling (x y)
  (declare (type double-float x y))
  (+ 0 (ceiling x y)))

(defun %fqd-round (x y)
  (declare (type double-float x y))
  (+ 0 (round x y)))

(defun %fqd-tail (x y)
  (declare (type double-float x y))
  (floor x y))

(deftest floor-quotient-double.values
  (list
   (list (%fqd-floor 13.75d0 2.5d0) (%fqd-truncate 13.75d0 2.5d0)
         (%fqd-ceiling 13.75d0 2.5d0) (%fqd-round 13.75d0 2.5d0))
   (list (%fqd-floor -13.75d0 2.5d0) (%fqd-truncate -13.75d0 2.5d0)
         (%fqd-ceiling -13.75d0 2.5d0) (%fqd-round -13.75d0 2.5d0))
   (list (%fqd-floor 13.75d0 -2.5d0) (%fqd-truncate 13.75d0 -2.5d0)
         (%fqd-ceiling 13.75d0 -2.5d0) (%fqd-round 13.75d0 -2.5d0))
   (list (%fqd-floor -13.75d0 -2.5d0) (%fqd-truncate -13.75d0 -2.5d0)
         (%fqd-ceiling -13.75d0 -2.5d0) (%fqd-round -13.75d0 -2.5d0))
   (list (%fqd-floor 15d0 4d0) (%fqd-truncate 15d0 4d0)
         (%fqd-ceiling 15d0 4d0) (%fqd-round 15d0 4d0))
   (list (%fqd-floor -15d0 4d0) (%fqd-truncate -15d0 4d0)
         (%fqd-ceiling -15d0 4d0) (%fqd-round -15d0 4d0))
   (list (%fqd-floor 1d15 3d0) (%fqd-truncate 1d15 3d0)
         (%fqd-ceiling 1d15 3d0) (%fqd-round 1d15 3d0)))
  ((5 5 6 6)
   (-6 -5 -5 -6)
   (-6 -5 -5 -6)
   (5 5 6 6)
   (3 3 4 4)
   (-4 -3 -3 -4)
   (333333333333333 333333333333333 333333333333334 333333333333333)))

(deftest floor-quotient-double.mixed-operands
  (list (+ 0 (floor 15d0 2)) (+ 0 (truncate 15d0 2))
        (+ 0 (ceiling 15d0 2)) (+ 0 (round 15d0 2))
        (+ 0 (floor 15d0 2f0)) (+ 0 (truncate 15d0 2f0))
        (+ 0 (ceiling 15d0 2f0)) (+ 0 (round 15d0 2f0))
        (+ 0 (floor 2 15d0)) (+ 0 (ceiling 2f0 15d0)))
  (7 7 8 8 7 7 8 8 0 1))

(deftest floor-quotient-double.multiple-values
  (list (multiple-value-list (floor 13.75d0 2.5d0))
        (multiple-value-list (truncate -13.75d0 2.5d0))
        (multiple-value-list (ceiling -13.75d0 2.5d0))
        (multiple-value-list (round 13.75d0 2.5d0))
        (multiple-value-list (%fqd-tail 13.75d0 2.5d0))
        (multiple-value-bind (q r) (floor 15d0 4d0) (list q r))
        (list (nth-value 0 (floor 13.75d0 2.5d0))
              (nth-value 1 (floor 13.75d0 2.5d0))))
  ((5 1.25d0) (-5 -1.25d0) (-5 -1.25d0) (6 -1.25d0) (5 1.25d0)
   (3 3.0d0) (5 1.25d0)))

(deftest floor-quotient-double.errors
  (list
   (handler-case (floor 1d0 0d0) (division-by-zero () :division-by-zero))
   (handler-case (truncate 1d0 0d0) (division-by-zero () :division-by-zero))
   (handler-case (ceiling 1d0 0d0) (division-by-zero () :division-by-zero))
   (handler-case (round 1d0 0d0) (division-by-zero () :division-by-zero))
   (handler-case (floor 1d300 1d-100) (floating-point-overflow () :overflow)))
  (:division-by-zero :division-by-zero :division-by-zero :division-by-zero
   :overflow))

(defun %fqd-bytes-floor (x y)
  (declare (type double-float x y))
  (let ((acc 0))
    (declare (type fixnum acc))
    (dotimes (i 1000 acc)
      (setf acc (+ acc (floor x y))))))

(deftest-compiled-only floor-quotient-double.no-remainder-allocation
  (let ((base (min-allocated-bytes (lambda () (dotimes (i 1000) (floor 6 3))) 5)))
    (list (<= (min-allocated-bytes
               (lambda () (%fqd-bytes-floor 13.75d0 2.5d0)) 5)
              (+ base 1024))
          (<= (min-allocated-bytes
               (lambda ()
                 (let ((x 13.75d0) (y 2.5d0))
                   (declare (type double-float x y))
                   (dotimes (i 1000)
                     (truncate x y) (ceiling x y) (round x y))))
               5)
              (+ base 1024))))
  (t t))

;;; Quotients that are not exactly representable, ties, signs, huge and tiny
;;; operands: the answers are SBCL's (it too rounds the double quotient).
(defun %fqd-f1 (x y) (declare (type double-float x y)) (+ 0 (floor x y)))
(defun %fqd-t1 (x y) (declare (type double-float x y)) (+ 0 (truncate x y)))
(defun %fqd-c1 (x y) (declare (type double-float x y)) (+ 0 (ceiling x y)))
(defun %fqd-r1 (x y) (declare (type double-float x y)) (+ 0 (round x y)))

(deftest floor-quotient-double.inexact-quotients
  (let ((*print-pretty* nil)
        (cases '((1d0 0.1d0) (0.3d0 0.1d0) (0.6d0 0.2d0) (0.9d0 0.3d0) (1d0 3d0) (2d0 0.2d0) (0.7d0 0.1d0) (1d15 3d0) (1d18 7d0) (9007199254740993d0 1d0) (1.0000000000000002d0 1d0) (0.9999999999999999d0 1d0) (-0.3d0 0.1d0) (-1d0 0.1d0) (1d20 3d0) (0.5d0 1d0) (1.5d0 1d0) (2.5d0 1d0) (-0.5d0 1d0) (-2.5d0 1d0) (7d0 -2d0) (0d0 5d0) (-0d0 5d0) (123456789.123d0 0.001d0) (4.35d0 0.05d0) (1d22 1d0) (123.456d0 -0.1d0))))
    (with-output-to-string (s)
      (dolist (c cases)
        (write-string (prin1-to-string (list c (%fqd-f1 (first c) (second c)) (%fqd-t1 (first c) (second c))
                                           (%fqd-c1 (first c) (second c)) (%fqd-r1 (first c) (second c)))) s) (write-char #\| s))))
  "((1.0d0 0.1d0) 10 10 10 10)|((0.3d0 0.1d0) 2 2 3 3)|((0.6d0 0.2d0) 2 2 3 3)|((0.9d0 0.3d0) 3 3 3 3)|((1.0d0 3.0d0) 0 0 1 0)|((2.0d0 0.2d0) 10 10 10 10)|((0.7d0 0.1d0) 6 6 7 7)|((1.0d15 3.0d0) 333333333333333 333333333333333 333333333333334 333333333333333)|((1.0d18 7.0d0) 142857142857142864 142857142857142864 142857142857142864 142857142857142864)|((9.007199254740992d15 1.0d0) 9007199254740992 9007199254740992 9007199254740992 9007199254740992)|((1.0000000000000002d0 1.0d0) 1 1 2 1)|((0.9999999999999999d0 1.0d0) 0 0 1 1)|((-0.3d0 0.1d0) -3 -2 -2 -3)|((-1.0d0 0.1d0) -10 -10 -10 -10)|((1.0d20 3.0d0) 33333333333333331968 33333333333333331968 33333333333333331968 33333333333333331968)|((0.5d0 1.0d0) 0 0 1 0)|((1.5d0 1.0d0) 1 1 2 2)|((2.5d0 1.0d0) 2 2 3 2)|((-0.5d0 1.0d0) -1 0 0 0)|((-2.5d0 1.0d0) -3 -2 -2 -2)|((7.0d0 -2.0d0) -4 -3 -3 -4)|((0.0d0 5.0d0) 0 0 0 0)|((-0.0d0 5.0d0) 0 0 0 0)|((1.23456789123d8 0.001d0) 123456789123 123456789123 123456789123 123456789123)|((4.35d0 0.05d0) 86 86 87 87)|((1.0d22 1.0d0) 10000000000000000000000 10000000000000000000000 10000000000000000000000 10000000000000000000000)|((123.456d0 -0.1d0) -1235 -1234 -1234 -1235)|")
