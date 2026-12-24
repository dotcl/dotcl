;;; (LDB (BYTE S P) X) with S a variable whose range is proven inside [0, 62] (and P a literal or a variable inside [0, 62]) is
;;; computed as a shift and a mask on raw integers; with a wider or unknown S it takes the general path. The results are the
;;; same as the general LDB's for every X.

(declaim (notinline ldbv-ref ldbv-typed ldbv-typed-pos ldbv-lit-pos ldbv-wide ldbv-undeclared ldbv-sum))
(defun ldbv-ref (s p x) (ldb (byte s p) x))
(defun ldbv-typed (s x) (declare (type (integer 0 62) s) (type fixnum x)) (ldb (byte s 0) x))
(defun ldbv-lit-pos (s x) (declare (type (integer 0 62) s) (type fixnum x)) (ldb (byte s 5) x))
(defun ldbv-typed-pos (s p x) (declare (type (integer 0 62) s p) (type fixnum x)) (ldb (byte s p) x))
(defun ldbv-wide (s x) (declare (type (integer 0 100) s) (type integer x)) (ldb (byte s 3) x))
(defun ldbv-undeclared (s x) (ldb (byte s 0) x))
(defun ldbv-sum (n)
  ;; the chipz shape: variable size in a loop under a bit operation
  (declare (fixnum n))
  (let ((bits #xdeadbeef) (nb 32) (sum 0)) (declare (type (unsigned-byte 32) bits) (type (integer 0 32) nb) (fixnum sum))
    (dotimes (i n sum)
      (when (< nb 4) (setq bits #xdeadbeef nb 32))
      (let ((k (1+ (logand i 3)))) (declare (type (integer 0 32) k))
        (setq sum (logxor sum (ldb (byte k 0) bits)))
        (setq bits (ash bits (- k)) nb (- nb k))))))

(defparameter *ldbv-xs*
  (list 0 1 -1 2 255 #xdeadbeef most-positive-fixnum most-negative-fixnum (1- most-positive-fixnum) (1+ most-negative-fixnum)
        (expt 2 62) (- (expt 2 62)) (1- (expt 2 62))))
(defparameter *ldbv-big-xs* (list (expt 2 100) (- (expt 2 100)) (1+ (expt 2 70)) (- 1 (expt 2 70))))

(defun ldbv-check (fn args-of sizes poses xs)
  (loop for s in sizes always
    (loop for p in poses always
      (loop for x in xs always
        (let ((got (apply fn (funcall args-of s p x))) (want (ldbv-ref s p x)))
          (or (eql got want) (progn (format t "~&MISMATCH ~s ~s ~s -> ~s want ~s~%" s p x got want) nil)))))))

(deftest ldb-variable-size.boundary-sizes
  (ldbv-check #'ldbv-typed (lambda (s p x) (declare (ignore p)) (list s x)) '(0 1 2 31 32 33 61 62) '(0) *ldbv-xs*)
  t)
(deftest ldb-variable-size.literal-position
  (ldbv-check #'ldbv-lit-pos (lambda (s p x) (declare (ignore p)) (list s x)) '(0 1 31 61 62) '(5) *ldbv-xs*)
  t)
(deftest ldb-variable-size.variable-position
  (ldbv-check #'ldbv-typed-pos (lambda (s p x) (list s p x)) '(0 1 7 62) '(0 1 5 31 62) *ldbv-xs*)
  t)
(deftest ldb-variable-size.wide-size-takes-the-general-path
  (ldbv-check #'ldbv-wide (lambda (s p x) (declare (ignore p)) (list s x)) '(0 1 62 63 64 70 100) '(3) (append *ldbv-xs* *ldbv-big-xs*))
  t)
(deftest ldb-variable-size.undeclared-size
  (ldbv-check #'ldbv-undeclared (lambda (s p x) (declare (ignore p)) (list s x)) '(0 1 62 63 64 70 200) '(0) (append *ldbv-xs* *ldbv-big-xs*))
  t)
(deftest ldb-variable-size.out-of-range-size-is-an-error-as-before
  (list (handler-case (ldbv-undeclared -1 5) (error () :error))
        (handler-case (ldbv-typed 70 5) (error () :error)))
  (:error :error))
(deftest ldb-variable-size.loop-under-a-bit-operation
  (ldbv-sum 1000)
  ;; checked against the general path below
  #.(let ((bits #xdeadbeef) (nb 32) (sum 0))
      (dotimes (i 1000 sum)
        (when (< nb 4) (setq bits #xdeadbeef nb 32))
        (let ((k (1+ (logand i 3))))
          (setq sum (logxor sum (ldb (byte k 0) bits)))
          (setq bits (ash bits (- k)) nb (- nb k))))))

(setf dotcl:*save-sil* t)
(defun ldbv-generic-calls (fn)
  (let ((s (format nil "~a" (dotcl:function-sil fn))) (k 0))
    (dolist (needle '("Runtime.LdbSized" "Runtime.Logxor2"))
      (let ((p 0)) (loop (let ((q (search needle s :start2 p))) (if q (progn (incf k) (setq p (+ q 1))) (return))))))
    k))
(deftest ldb-variable-size.sil-loop-has-no-generic-call (ldbv-generic-calls #'ldbv-sum) 0)
(setf dotcl:*save-sil* nil)
