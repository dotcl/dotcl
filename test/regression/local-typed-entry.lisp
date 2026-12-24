;;; regression: LABELS / FLET functions with declared parameter and return
;;; types get the typed entry a global DEFUN with the same FTYPE gets. Their
;;; direct self-calls go through the typed body, so recursion boxes no values,
;;; and the ordinary entry still checks the declarations from (safety 1) up.

(defun %lte-outcome (thunk)
  (handler-case (funcall thunk)
    (type-error (e) (list :type-error (type-error-datum e) (type-error-expected-type e)))
    (error (e) (list :error (type-of e)))))

;; The same Fib from a declaimed global FTYPE and a LABELS FTYPE, at each
;; safety, so the checks of the local entry can be compared with the global one.
(declaim (ftype (function (fixnum) fixnum) %lte-g0))
(defun %lte-g0 (n)
  (declare (fixnum n) (optimize (safety 0)))
  (if (< n 2) n (+ (%lte-g0 (- n 1)) (%lte-g0 (- n 2)))))
(declaim (ftype (function (fixnum) fixnum) %lte-g1))
(defun %lte-g1 (n)
  (declare (fixnum n) (optimize (safety 1)))
  (if (< n 2) n (+ (%lte-g1 (- n 1)) (%lte-g1 (- n 2)))))
(declaim (ftype (function (fixnum) fixnum) %lte-g3))
(defun %lte-g3 (n)
  (declare (fixnum n) (optimize (safety 3)))
  (if (< n 2) n (+ (%lte-g3 (- n 1)) (%lte-g3 (- n 2)))))

(defun %lte-l0 (x)
  (declare (optimize (safety 0)))
  (labels ((f (k)
             (declare (fixnum k) (optimize (safety 0)))
             (if (< k 2) k (+ (f (- k 1)) (f (- k 2))))))
    (declare (ftype (function (fixnum) fixnum) f))
    (f x)))
(defun %lte-l1 (x)
  (declare (optimize (safety 1)))
  (labels ((f (k)
             (declare (fixnum k) (optimize (safety 1)))
             (if (< k 2) k (+ (f (- k 1)) (f (- k 2))))))
    (declare (ftype (function (fixnum) fixnum) f))
    (f x)))
(defun %lte-l3 (x)
  (declare (optimize (safety 3)))
  (labels ((f (k)
             (declare (fixnum k) (optimize (safety 3)))
             (if (< k 2) k (+ (f (- k 1)) (f (- k 2))))))
    (declare (ftype (function (fixnum) fixnum) f))
    (f x)))

(deftest-compiled-only local-typed-entry.safety-checks
  (list (equal (%lte-outcome (lambda () (%lte-l0 "x")))
               (%lte-outcome (lambda () (%lte-g0 "x"))))
        (%lte-outcome (lambda () (%lte-l1 "x")))
        (%lte-outcome (lambda () (%lte-l3 "x")))
        (%lte-outcome (lambda () (%lte-l1 1.5d0)))
        (list (%lte-l0 10) (%lte-l1 10) (%lte-l3 10)))
  (t (:type-error "x" fixnum) (:type-error "x" fixnum)
   (:type-error 1.5d0 fixnum) (55 55 55)))

;; The ftype declaration and the `the' forms both give the local function the
;; typed entry, and the escaped function object carries it too.
(defun %lte-ftype (n)
  (labels ((fib (k)
             (declare (fixnum k))
             (if (< k 2) k (+ (fib (- k 1)) (fib (- k 2))))))
    (declare (ftype (function (fixnum) fixnum) fib))
    (values (fib n) (dotcl::%typed-entry-signature (function fib)))))

(defun %lte-the (n)
  (labels ((fib (k)
             (declare (fixnum k))
             (the fixnum
               (if (< k 2) k
                   (the fixnum (+ (the fixnum (fib (- k 1)))
                                  (the fixnum (fib (- k 2)))))))))
    (values (fib n) (dotcl::%typed-entry-signature (function fib)))))

(deftest local-typed-entry.values
  (list (%lte-ftype 10) (%lte-the 10))
  (55 55))

(deftest-emitting-only local-typed-entry.signature
  (list (multiple-value-list (%lte-ftype 10))
        (multiple-value-list (%lte-the 10)))
  ((55 "L>L") (55 "L>L")))

;; Mutual recursion in a LABELS group, each member declared.
(deftest local-typed-entry.mutual-recursion
  (labels ((ev (n) (declare (fixnum n)) (if (zerop n) 1 (od (1- n))))
           (od (n) (declare (fixnum n)) (if (zerop n) 0 (ev (1- n)))))
    (declare (ftype (function (fixnum) fixnum) ev od))
    (list (ev 100) (od 100) (ev 101) (od 101)))
  (1 0 0 1))

;; A local function that escapes through #'F and is also called by FUNCALL
;; keeps working; the calls by name still use the typed entry.
(defun %lte-escape (n)
  (labels ((f (k)
             (declare (fixnum k))
             (if (< k 2) k (+ (f (- k 1)) (f (- k 2)))))
           (g (k j)
             (declare (fixnum k j))
             (+ (f k) (funcall #'f k) (funcall (function f) k) j)))
    (declare (ftype (function (fixnum) fixnum) f))
    (list (f n) (g n 1) (funcall #'f n) (funcall (function f) n))))

(deftest local-typed-entry.escape-and-funcall
  (%lte-escape 10)
  (55 166 55 55))

;; A local function that closes over a variable is still a closure; the
;; declaration does not turn it into a typed body without an environment.
(defun %lte-closure (n)
  (let ((c 0))
    (labels ((f (k)
               (declare (fixnum k))
               (incf c)
               (+ k c)))
      (declare (ftype (function (fixnum) fixnum) f))
      (list (f n) c (funcall (lambda () c))))))

(deftest local-typed-entry.closure
  (%lte-closure 5)
  (6 1 1))

;; A result outside the declared return type is a TYPE-ERROR from (safety 1)
;; up, as for a global typed entry.
(defun %lte-overflow (x)
  (labels ((f (k)
             (declare (fixnum k))
             (if (zerop k)
                 (+ most-positive-fixnum 1)
                 (+ 0 (f (1- k))))))
    (declare (ftype (function (fixnum) fixnum) f))
    (f x)))

(deftest-compiled-only local-typed-entry.return-overflow
  (%lte-outcome (lambda () (%lte-overflow 0)))
  (:type-error 9223372036854775808 fixnum))
