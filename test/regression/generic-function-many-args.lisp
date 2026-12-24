;;; A generic function called with 5 to 8 arguments hands the caller's value mode to the method it dispatches to,
;;; as it does with up to 4: a method that returns (VALUES ...) to a MULTIPLE-VALUE-BIND made a values record
;;; (cl-ppcre's SCAN, called with :START :END :REAL-START-POS, 96 B a call). Same values for every argument
;;; count, lambda list shape, method combination and thread.

(require "dotcl-thread")

(defun %gm-bytes (thunk)
  (funcall thunk)
  (min-allocated-bytes-logged thunk 3))

(defgeneric %gm-k (a b &key k1 k2 k3))
(defmethod %gm-k ((a fixnum) b &key k1 k2 k3) (declare (ignorable k3)) (values a b k1 k2))
(defgeneric %gm-p6 (a b c d e f))
(defmethod %gm-p6 ((a fixnum) b c d e f) (values a b c d))
(defgeneric %gm-p8 (a b c d e f g h))
(defmethod %gm-p8 ((a fixnum) b c d e f g h) (values a b c d))

(defun %gm-run-k (n) (dotimes (i n) (multiple-value-bind (a b c d) (%gm-k 1 2 :k1 3 :k2 4 :k3 5) (declare (ignore a b c d)))))
(defun %gm-run-p6 (n) (dotimes (i n) (multiple-value-bind (a b c d) (%gm-p6 1 2 3 4 5 6) (declare (ignore a b c d)))))
(defun %gm-run-p8 (n) (dotimes (i n) (multiple-value-bind (a b c d) (%gm-p8 1 2 3 4 5 6 7 8) (declare (ignore a b c d)))))

(deftest-compiled-only generic-many-args.no-values-record
  (list (< (%gm-bytes (lambda () (%gm-run-k 10000))) 1000000)
        (< (%gm-bytes (lambda () (%gm-run-p6 10000))) 1000000)
        (< (%gm-bytes (lambda () (%gm-run-p8 10000))) 1000000))
  (t t t))

(defgeneric %gm-n (a &rest r))
(defmethod %gm-n ((a fixnum) &rest r) (values a (length r) r))
(defgeneric %gm-o (a &optional b c d e f g))
(defmethod %gm-o ((a fixnum) &optional (b :b) (c :c) (d :d) (e :e) (f :f) (g :g)) (list a b c d e f g))
(defgeneric %gm-a (a b c d e f))
(defmethod %gm-a ((a fixnum) b c d e f) (list :primary a b))
(defmethod %gm-a :around ((a fixnum) b c d e f) (cons :around (call-next-method)))
(defmethod %gm-a ((a (eql 7)) b c d e f) (list :eql (call-next-method)))
(defgeneric %gm-nv (a b c d e f g))
(defmethod %gm-nv ((a fixnum) b c d e f g) (+ a b c d e f g))
(defgeneric %gm-v (a b c d e f g h))
(defmethod %gm-v ((a fixnum) b c d e f g h) (values))
(defgeneric %gm-m (a b c d e f g h))
(defmethod %gm-m ((a fixnum) b c d e f g h) (values a b c d e f g h))

(deftest generic-many-args.values
  (list (multiple-value-list (%gm-n 1 2 3 4 5 6 7))
        (multiple-value-list (%gm-n 1))
        (%gm-o 1) (%gm-o 1 2 3 4 5) (%gm-o 1 2 3 4 5 6 7)
        (%gm-a 1 2 3 4 5 6) (%gm-a 7 2 3 4 5 6)
        (%gm-nv 1 2 3 4 5 6 7)
        (multiple-value-list (%gm-v 1 2 3 4 5 6 7 8))
        (multiple-value-list (%gm-m 1 2 3 4 5 6 7 8))
        (multiple-value-list (%gm-k 1 2 :k1 3 :k2 4 :k3 5))
        (multiple-value-list (%gm-k 1 2 :k3 5))
        (multiple-value-list (%gm-k 1 2))
        (multiple-value-bind (a b c d e f g h) (%gm-m 1 2 3 4 5 6 7 8) (list a b c d e f g h))
        (multiple-value-bind (a b) (%gm-m 1 2 3 4 5 6 7 8) (list a b))
        (list (%gm-m 1 2 3 4 5 6 7 8)) 
        (apply #'%gm-m (list 1 2 3 4 5 6 7 8))
        (multiple-value-list (funcall #'%gm-m 1 2 3 4 5 6 7 8))
        (multiple-value-list (multiple-value-call #'%gm-m 1 2 3 (values 4 5) 6 7 8)))
  ((1 6 (2 3 4 5 6 7)) (1 0 nil)
   (1 :b :c :d :e :f :g) (1 2 3 4 5 :f :g) (1 2 3 4 5 6 7)
   (:around :primary 1 2) (:around :eql (:primary 7 2))
   28
   nil
   (1 2 3 4 5 6 7 8)
   (1 2 3 4) (1 2 nil nil) (1 2 nil nil)
   (1 2 3 4 5 6 7 8) (1 2)
   (1)
   1
   (1 2 3 4 5 6 7 8) (1 2 3 4 5 6 7 8)))

(deftest generic-many-args.boundaries
  (let ((counts nil))
    (defgeneric %gm-cnt (&rest args))
    (defmethod %gm-cnt (&rest args) (length args))
    (setq counts (list (%gm-cnt) (%gm-cnt 1) (%gm-cnt 1 2 3 4) (%gm-cnt 1 2 3 4 5) (%gm-cnt 1 2 3 4 5 6 7 8) (%gm-cnt 1 2 3 4 5 6 7 8 9)))
    counts)
  (0 1 4 5 8 9))

(deftest generic-many-args.errors-and-redefinition
  (list (handler-case (%gm-p8 :x 2 3 4 5 6 7 8) (error () :no-method))
        (handler-case (%gm-p8 1 2 3) (error () :wrong-args))
        (handler-case (%gm-k 1 2 :bad 3) (error () :bad-key))
        (progn (defmethod %gm-p8 ((a symbol) b c d e f g h) (list :sym a))
               (%gm-p8 :x 2 3 4 5 6 7 8))
        (progn (remove-method #'%gm-p8 (find-method #'%gm-p8 nil (list 'symbol t t t t t t t)))
               (handler-case (%gm-p8 :x 2 3 4 5 6 7 8) (error () :no-method-again)))
        (multiple-value-list (%gm-p8 1 2 3 4 5 6 7 8)))
  (:no-method :wrong-args :bad-key (:sym :x) :no-method-again (1 2 3 4)))

(deftest generic-many-args.threads
  (let* ((n 4)
         (ths (loop for k below n
                    collect (let ((k k))
                              (dotcl-thread:make-thread
                               (lambda ()
                                 (let ((ok t))
                                   (dotimes (i 2000)
                                     (multiple-value-bind (a b c d) (%gm-m k i 3 4 5 6 7 8)
                                       (unless (and (= a k) (= b i) (= c 3) (= d 4)) (setq ok nil)))
                                     (multiple-value-bind (a b) (%gm-k k i :k1 i)
                                       (unless (and (= a k) (= b i)) (setq ok nil))))
                                   ok))))))
         (results (mapcar #'dotcl-thread:thread-join ths)))
    results)
  (t t t t))
