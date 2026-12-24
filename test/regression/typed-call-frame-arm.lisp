;;; A typed (fixnum / double-float) function called through FUNCALL answers the same whether or not it
;;; records a frame: values, multiple values, tail calls, non-local exits, handlers, backtraces,
;;; redefinition, and a runaway recursion is still caught as a storage condition.

(defvar *tcf-bt* nil)
(defun tcf-named (n) (declare (fixnum n)) (+ n 1))
(defun tcf-named2 (a b) (declare (fixnum a b)) (+ a b))
(defun tcf-named-d (x) (declare (double-float x)) (* x 2d0))
(defun tcf-mv (n) (declare (fixnum n)) (values n (+ n 1) (+ n 2)))
(defun tcf-throw (n) (declare (fixnum n)) (throw 'tcf-tag (* n 10)))
(defun tcf-probe (n) (declare (fixnum n)) (setf *tcf-bt* (dotcl:backtrace)) n)
(defun tcf-err (n) (declare (fixnum n)) (error "tcf ~D" n))

(defun tcf-call1 (f n) (declare (function f) (fixnum n)) (funcall f n))
(defun tcf-call2 (f a b) (declare (function f) (fixnum a b)) (funcall f a b))
(defun tcf-calld (f x) (declare (function f) (double-float x)) (funcall f x))
(defun tcf-tail (f n) (declare (function f) (fixnum n)) (funcall f n))

(deftest typed-call-frame-arm.named-and-anonymous
  (list (tcf-call1 #'tcf-named 41)
        (tcf-call1 (lambda (n) (declare (fixnum n)) (* n 2)) 21)
        (tcf-call2 #'tcf-named2 40 2)
        (tcf-call2 (lambda (a b) (declare (fixnum a b)) (- a b)) 50 8)
        (tcf-calld #'tcf-named-d 1.5d0)
        (tcf-calld (lambda (x) (declare (double-float x)) (+ x 0.5d0)) 1d0))
  (42 42 42 42 3.0d0 1.5d0))

(deftest typed-call-frame-arm.multiple-values
  (list (multiple-value-list (tcf-call1 #'tcf-mv 5))
        (multiple-value-list (tcf-call1 (lambda (n) (declare (fixnum n)) (values n :x)) 3))
        (multiple-value-bind (a b) (tcf-call1 #'tcf-mv 1) (list a b))
        (tcf-call1 #'tcf-mv 9))
  ((5 6 7) (3 :x) (1 2) 9))

(deftest typed-call-frame-arm.tail-call
  (list (tcf-tail #'tcf-named 1)
        (tcf-tail (lambda (n) (declare (fixnum n)) (tcf-tail #'tcf-named (* n 2))) 20))
  (2 41))

(deftest typed-call-frame-arm.non-local-exits
  (list (catch 'tcf-tag (tcf-call1 #'tcf-throw 4))
        (block b (tcf-call1 (lambda (n) (declare (fixnum n)) (return-from b (+ n 100))) 5))
        (catch 'tcf-tag (tcf-call1 (lambda (n) (declare (fixnum n)) (tcf-call1 #'tcf-throw n)) 3))
        (tcf-call1 #'tcf-named 1))
  (40 105 30 2))

(deftest typed-call-frame-arm.handlers-and-unwind
  (let ((log nil))
    (list (handler-case (tcf-call1 #'tcf-err 7) (error (e) (princ-to-string e)))
          (handler-case (unwind-protect (tcf-call1 #'tcf-err 8) (push :cleanup log)) (error () :caught))
          (handler-bind ((error (lambda (c) (declare (ignore c)) (push :handler log))))
            (handler-case (tcf-call1 #'tcf-err 9) (error () :done)))
          (reverse log)))
  ("tcf 7" :caught :done (:cleanup)))

(deftest typed-call-frame-arm.backtrace-shows-the-named-frame
  (progn
    (setq *tcf-bt* nil)
    (tcf-call1 #'tcf-probe 3)
    (and (search "TCF-PROBE" (princ-to-string *tcf-bt*)) t))
  t)

(deftest typed-call-frame-arm.wrong-type-argument-still-an-error
  (list (handler-case (funcall #'tcf-named "x") (error () :error))
        (handler-case (funcall (lambda (n) (declare (fixnum n)) n) 1.5d0) (error () :error)))
  (:error :error))

(deftest typed-call-frame-arm.redefinition
  (progn
    (defun tcf-redef (n) (declare (fixnum n)) (+ n 1))
    (let ((a (tcf-call1 #'tcf-redef 1)))
      (defun tcf-redef (n) (declare (fixnum n)) (+ n 100))
      (list a (tcf-call1 #'tcf-redef 1) (tcf-call1 (symbol-function 'tcf-redef) 1))))
  (2 101 101))

(deftest typed-call-frame-arm.many-calls-keep-working
  (let ((f (lambda (n) (declare (fixnum n)) (logand (+ n 3) 255))) (s 0))
    (declare (fixnum s))
    (dotimes (i 100000) (setq s (logxor s (the fixnum (funcall f i)))))
    (list (typep s 'fixnum) (tcf-call1 #'tcf-named 7)))
  (t 8))

(defun tcf-run (n) (declare (fixnum n)) (+ 1 (the fixnum (tcf-run (+ n 1)))))
(defvar *tcf-closure* nil)
(deftest typed-call-frame-arm.runaway-recursion-is-caught
  (progn
    (setq *tcf-closure* (lambda (n) (declare (fixnum n)) (+ 1 (the fixnum (funcall *tcf-closure* (+ n 1))))))
    (list (handler-case (funcall *tcf-closure* 0) (storage-condition () :storage-condition) (error () :error))
          (handler-case (tcf-run 0) (storage-condition () :storage-condition) (error () :error))
          (tcf-call1 #'tcf-named 1)))
  (:storage-condition :storage-condition 2))
