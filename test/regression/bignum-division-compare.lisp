;;; FLOOR, TRUNCATE and CEILING of integers where one or both is a bignum, and the comparisons and sign
;;; tests of bignums, answer what the definitions say (an independent check through the identity and the
;;; rounding rule, and through the rational path) at the fixnum / bignum boundaries and with negative
;;; and huge operands.

(defparameter *bdc-values*
  (let ((base (list 0 1 2 3 7 1000 (expt 2 31) (expt 2 32) (1- (expt 2 62)) (expt 2 62) (1+ (expt 2 62))
                    (1- (expt 2 63)) (expt 2 63) (1+ (expt 2 63)) (1- (expt 2 64)) (expt 2 64) (1+ (expt 2 64))
                    (expt 3 100) (1+ (expt 10 40)) (expt 2 300) (- (expt 2 300) 17))))
    (remove-duplicates (append base (mapcar #'- base)))))

(defun bdc-check (op a b)
  (multiple-value-bind (q r) (funcall op a b)
    (and (integerp q) (integerp r) (= a (+ (* q b) r))
         (ecase op
           (floor (or (zerop r) (eq (minusp r) (minusp b))) )
           (ceiling (or (zerop r) (not (eq (minusp r) (minusp b)))))
           (truncate (or (zerop r) (eq (minusp r) (minusp a)))))
         (< (abs r) (abs b)))))

(deftest bignum-division-compare.identities
  (let ((bad nil))
    (dolist (a *bdc-values*)
      (dolist (b *bdc-values*)
        (unless (zerop b)
          (dolist (op '(floor ceiling truncate))
            (unless (bdc-check op a b) (push (list op a b) bad))))))
    (length bad))
  0)

(deftest bignum-division-compare.same-as-the-rational-path
  (let ((bad nil))
    (dolist (a *bdc-values*)
      (dolist (b *bdc-values*)
        (unless (zerop b)
          (let ((ratio (/ a b)))
            (unless (and (= (floor a b) (floor ratio)) (= (ceiling a b) (ceiling ratio))
                         (= (truncate a b) (truncate ratio))
                         (= (mod a b) (- a (* b (floor ratio)))) (= (rem a b) (- a (* b (truncate ratio)))))
              (push (list a b) bad))))))
    (length bad))
  0)

(deftest bignum-division-compare.known-values
  (list (multiple-value-list (floor (- (expt 2 64)) 3)) (multiple-value-list (ceiling (- (expt 2 64)) 3))
        (multiple-value-list (truncate (- (expt 2 64)) 3)) (multiple-value-list (floor (expt 2 64) -3))
        (multiple-value-list (floor 7 (expt 2 64))) (multiple-value-list (floor -7 (expt 2 64)))
        (multiple-value-list (ceiling -7 (expt 2 64))) (multiple-value-list (truncate -7 (expt 2 64)))
        (multiple-value-list (floor (expt 2 63) -1)) (multiple-value-list (floor most-negative-fixnum -1)))
  ((-6148914691236517206 2) (-6148914691236517205 -1) (-6148914691236517205 -1) (-6148914691236517206 -2)
   (0 7) (-1 18446744073709551609) (0 -7) (0 -7)
   (-9223372036854775808 0) (9223372036854775808 0)))

(defun bdc-zero-error (thunk) (handler-case (progn (funcall thunk) :no-error) (division-by-zero () :division-by-zero)))

(deftest bignum-division-compare.division-by-zero
  (list (bdc-zero-error (lambda () (floor (expt 2 70) 0))) (bdc-zero-error (lambda () (ceiling (expt 2 70) 0)))
        (bdc-zero-error (lambda () (truncate (- (expt 2 70)) 0))) (bdc-zero-error (lambda () (mod (expt 2 70) 0)))
        (bdc-zero-error (lambda () (rem (expt 2 70) 0))))
  (:division-by-zero :division-by-zero :division-by-zero :division-by-zero :division-by-zero))

(deftest bignum-division-compare.comparisons
  (let ((bad nil))
    (dolist (a *bdc-values*)
      (dolist (b *bdc-values*)
        (let ((c (cond ((< (- a b) 0) -1) ((> (- a b) 0) 1) (t 0))))   ; by the difference, an independent path
          (unless (and (eq (< a b) (= c -1)) (eq (> a b) (= c 1)) (eq (<= a b) (<= c 0)) (eq (>= a b) (>= c 0))
                       (eq (= a b) (= c 0)) (eq (/= a b) (/= c 0))
                       (eq (and (if (< a b) t nil) t) (= c -1)) (eq (and (if (>= a b) t nil) t) (>= c 0))
                       (eq (minusp a) (< a 0)) (eq (plusp a) (> a 0)))
            (push (list a b) bad)))))
    (length bad))
  0)

(defun bdc-lt (a b) (if (< a b) :lt (if (> a b) :gt :eq)))
(deftest bignum-division-compare.fused-branches
  (list (bdc-lt (expt 2 64) (expt 2 65)) (bdc-lt (expt 2 65) (expt 2 64)) (bdc-lt (expt 2 64) (expt 2 64))
        (bdc-lt (- (expt 2 64)) 5) (bdc-lt 5 (- (expt 2 64))) (bdc-lt (expt 2 64) 5) (bdc-lt 5 (expt 2 64))
        (bdc-lt most-positive-fixnum (1+ most-positive-fixnum)) (bdc-lt most-negative-fixnum (1- most-negative-fixnum))
        (bdc-lt (expt 2 64) 1.5d0) (bdc-lt 1/2 (expt 2 64)))
  (:lt :gt :eq :lt :gt :gt :lt :lt :gt :gt :lt))

(defvar *bdc-big-a* (+ (expt 3 330) 1234567))
(defvar *bdc-big-b* (+ (expt 3 250) 7654321))
(defun bdc-floor-loop (n) (let ((s 0)) (dotimes (i n s) (multiple-value-bind (q r) (floor *bdc-big-a* *bdc-big-b*) (setq s (logxor (logand q 255) (logand r 255)))))))

(deftest-compiled-only bignum-division-compare.floor-allocation
  (progn (bdc-floor-loop 100)
         ;; 512 bytes an operation before (the general rational path builds products by the
         ;; denominators and the remainder from them); one division now
         (< (min-allocated-bytes (lambda () (bdc-floor-loop 1000))) 400000))
  t)
