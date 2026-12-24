;;; regression: skip-under-interp
;;; A self-recursive function with a typed entry whose result is an object (a declaimed FTYPE with
;;; result T, or the entry its own declarations give it): a call to itself used as an argument of
;;; another call to itself gave the raw argument slot the object it returned, read as an integer
;;; address. The value was garbage and the recursion never ended (a stack overflow in ACK).

(declaim (ftype (function (fixnum fixnum) t) %tsr-g1 %tsr-g3))
(defun %tsr-g1 (m n) (declare (fixnum m n)) (if (= m 0) n (%tsr-g1 (- m 1) (%tsr-g1 0 (+ n 1)))))
(defun %tsr-g3 (m n)
  (declare (fixnum m n))
  (cond ((= m 0) (+ n 1)) ((= n 0) (%tsr-g3 (- m 1) 1)) (t (%tsr-g3 (- m 1) (%tsr-g3 m (- n 1))))))

;; The same without a declaimed FTYPE: the declarations give the entry.
(defun %tsr-ack (m n)
  (declare (fixnum m n))
  (cond ((= m 0) (+ n 1)) ((= n 0) (%tsr-ack (- m 1) 1)) (t (%tsr-ack (- m 1) (%tsr-ack m (- n 1))))))
(defun %tsr-depth (n) (declare (fixnum n)) (if (< n 1) 0 (+ 1 (%tsr-depth (- n 1)))))
(defun %tsr-fib (n) (declare (fixnum n)) (if (< n 2) n (+ (%tsr-fib (- n 1)) (%tsr-fib (- n 2)))))
(defun %tsr-big (n) (declare (fixnum n)) (if (< n 1) 1 (* 3 (%tsr-big (- n 1)))))

(deftest-emitting-only typed-entry-self-recursive.signatures
  (mapcar (lambda (f) (dotcl::%typed-entry-signature (fdefinition f)))
          '(%tsr-g1 %tsr-g3 %tsr-ack %tsr-depth %tsr-fib %tsr-big))
  ("LL>O" "LL>O" "LL>O" "L>O" "L>O" "L>O"))

(deftest typed-entry-self-recursive.values
  (list (%tsr-g1 3 0) (%tsr-g1 0 5) (%tsr-g3 1 1) (%tsr-g3 2 2) (%tsr-g3 3 3)
        (%tsr-ack 2 3) (%tsr-ack 3 3) (%tsr-ack 2 300)
        (%tsr-depth 0) (%tsr-depth 1) (%tsr-depth 1000)
        (%tsr-fib 20)
        (%tsr-big 5) (%tsr-big 50))
  (3 5 3 7 61 9 61 603 0 1 1000 6765 243 717897987691852588770249))

;; Depth: as deep as the same function without the entry reaches.
(deftest-compiled-only typed-entry-self-recursive.depth
  (list (%tsr-depth 10000) (%tsr-depth 100000) (%tsr-ack 2 2000)
        (handler-case (%tsr-depth (expt 2 70)) (type-error () :type-error)))
  (10000 100000 4003 :type-error))

(deftest typed-entry-self-recursive.redefinition
  (progn
    (defun %tsr-r (m n) (declare (fixnum m n)) (if (= m 0) n (%tsr-r (- m 1) (%tsr-r 0 (+ n 1)))))
    (let ((a (%tsr-r 4 0)))
      (eval '(defun %tsr-r (m n) (if (= m 0) (* 2 n) (%tsr-r (- m 1) (%tsr-r 0 (+ n 1))))))
      (list a (%tsr-r 4 1) (funcall #'%tsr-r 1 1) (apply #'%tsr-r '(0 3)))))
  (4 92 8 6))
