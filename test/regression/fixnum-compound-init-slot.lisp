;;; A variable declared exactly FIXNUM whose init is a compound form that is not provably a fixnum
;;; takes a raw int64 slot filled by the checked unbox of the value: a value that is not a fixnum is
;;; the declaration's TYPE-ERROR (datum and FIXNUM), as before; values that fit, other declared
;;; types, safety 0 and undeclared variables are unchanged.

(defun fcis-id (x) (let ((b (identity x))) (declare (fixnum b)) (+ b 1)))
(defun fcis-car (x) (let ((b (car x))) (declare (fixnum b)) (+ b 1)))
(defun fcis-mul (x) (let ((b (* x 2))) (declare (fixnum b)) (+ b 1)))
(defun fcis-range (x) (let ((b (+ x 1))) (declare (type (integer 0 10) b)) (+ b 1)))
(defun fcis-s0 (x) (declare (optimize (safety 0))) (let ((b (identity x))) (declare (fixnum b)) (+ b 1)))
(defun fcis-s3 (x) (declare (optimize (safety 3))) (let ((b (identity x))) (declare (fixnum b)) (+ b 1)))
(defun fcis-sb64 (x) (let ((b (identity x))) (declare (type (signed-byte 64) b)) (+ b 1)))
(defun fcis-ub64 (x) (let ((b (identity x))) (declare (type (unsigned-byte 64) b)) (+ b 1)))
(defun fcis-undecl (x) (let ((b (identity x))) (+ b 1)))
(defun fcis-values (x) (let ((b (values x 5))) (declare (fixnum b)) (+ b 1)))
(defun fcis-floor (x) (let ((b (floor x 2))) (declare (fixnum b)) (+ b 1)))
(defun fcis-setq (x y) (let ((b (identity x))) (declare (fixnum b)) (setq b (identity y)) (+ b 1)))
(defun fcis-loop (n) (let ((s 0)) (declare (fixnum s)) (dotimes (i n s) (let ((b (identity i))) (declare (fixnum b)) (setq s (+ s b))))))
(defun fcis-nested (n)
  (flet ((add (a b) (declare (fixnum a b)) (+ a b)))
    (let ((s 0)) (declare (fixnum s)) (dotimes (i n s) (setq s (add s (add i 1)))))))

(defmacro fcis-err (form)
  `(handler-case ,form (type-error (c) (list :type-error (type-error-datum c) (type-error-expected-type c)))))

(deftest-emitting-only fixnum-compound-init-slot.violations-are-type-errors
  (list (fcis-err (fcis-id "s")) (fcis-err (fcis-id 1.5d0)) (fcis-err (fcis-id (expt 10 30)))
        (fcis-err (fcis-car '(a))) (fcis-err (fcis-mul most-positive-fixnum))
        (fcis-err (fcis-range 20)) (fcis-err (fcis-s3 "s")) (fcis-err (fcis-ub64 -1))
        (fcis-err (fcis-setq 1 "x")))
  ((:type-error "s" fixnum) (:type-error 1.5d0 fixnum) (:type-error 1000000000000000000000000000000 fixnum)
   (:type-error a fixnum) (:type-error 18446744073709551614 fixnum)
   (:type-error 21 (integer 0 10)) (:type-error "s" fixnum) (:type-error -1 (unsigned-byte 64))
   (:type-error "x" fixnum)))

(deftest-emitting-only fixnum-compound-init-slot.valid-values-pass
  (list (fcis-id 5) (fcis-id 0) (fcis-id -3) (fcis-id (- (expt 2 63))) (fcis-id most-positive-fixnum)
        (fcis-car '(7)) (fcis-mul 5) (fcis-range 3) (fcis-sb64 (- (expt 2 63))) (fcis-ub64 (1- (expt 2 64)))
        (fcis-undecl (expt 2 70)) (fcis-values 4) (fcis-floor 9) (fcis-s0 5) (fcis-setq 1 2)
        (fcis-loop 1000) (fcis-nested 1000))
  (6 1 -2 #.(1+ (- (expt 2 63))) #.(1+ most-positive-fixnum) 8 11 5 #.(1+ (- (expt 2 63)))
   #.(expt 2 64) #.(1+ (expt 2 70)) 5 5 6 3 499500 500500))
