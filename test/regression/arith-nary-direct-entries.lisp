;;; #'+ #'- #'* #'/ called with 2 through 8 arguments (funcall, apply, curry) take
;;; direct entries that fold left exactly as the n-ary wrapper does.

(defvar *adn-p* #'+)
(defvar *adn-m* #'-)
(defvar *adn-t* #'*)
(defvar *adn-d* #'/)

(defun adn-err (thunk)
  (handler-case (funcall thunk)
    (type-error (e) (list :type-error (type-error-datum e)))
    (division-by-zero () :division-by-zero)))

(deftest arith-nary-direct-entries.values
  (list (funcall *adn-p* 1 2 3) (funcall *adn-p* 1 2 3 4) (funcall *adn-p* 1 2 3 4 5) (funcall *adn-p* 1.5 2 3/2)
        (funcall *adn-m* 10 3 2) (funcall *adn-m* 10 3 2 1)
        (funcall *adn-t* 2 3 4) (funcall *adn-t* 2 3 4 5) (funcall *adn-t* 1/2 2/3 3/4)
        (funcall *adn-d* 100 5 2) (funcall *adn-d* 100 5 2 2) (funcall *adn-d* 7 2 1)
        (funcall *adn-p* 1.0d0 2 3) (funcall *adn-p* #c(1 2) 3 4)
        (apply *adn-p* '(1 2 3)) (apply *adn-m* '(5 1 1)) (apply *adn-d* '(8 2 2))
        (reduce *adn-p* '(1 2 3 4 5)) (mapcar *adn-p* '(1 2) '(3 4) '(5 6)))
  (6 10 15 5.0 5 4 24 120 1/4 10 5 7/2 6.0d0 #c(8 2) 6 3 2 15 (9 12)))

(deftest arith-nary-direct-entries.errors
  (list (adn-err (lambda () (funcall *adn-p* 1 2 'a)))
        (adn-err (lambda () (funcall *adn-p* 'a 2 3)))
        (adn-err (lambda () (funcall *adn-p* 1 'a 3 4)))
        (adn-err (lambda () (funcall *adn-p* 1 2 3 "x")))
        (adn-err (lambda () (funcall *adn-m* 10 3 'b)))
        (adn-err (lambda () (funcall *adn-t* 2 'z 4)))
        (adn-err (lambda () (funcall *adn-d* 1 0 2)))
        (adn-err (lambda () (funcall *adn-d* 1 2 0))))
  ((:type-error a) (:type-error a) (:type-error a) (:type-error "x") (:type-error b) (:type-error z)
   :division-by-zero :division-by-zero))

(deftest arith-nary-direct-entries.big-values
  (list (funcall *adn-p* (expt 10 30) 1 1) (funcall *adn-t* (expt 10 20) (expt 10 20) 2)
        (funcall *adn-m* (- (expt 10 30)) 1 1))
  (1000000000000000000000000000002 20000000000000000000000000000000000000000 -1000000000000000000000000000002))

(deftest arith-nary-direct-entries.values-5-to-8
  (list (funcall *adn-p* 1 2 3 4 5) (funcall *adn-p* 1 2 3 4 5 6 7 8)
        (funcall *adn-m* 10 3 2 1 1) (funcall *adn-m* 100 1 1 1 1 1 1 1)
        (funcall *adn-t* 2 3 2 1 1) (funcall *adn-t* 2 2 2 2 2 2 2 2)
        (funcall *adn-d* 120 3 2 2 1) (funcall *adn-d* 512 2 2 2 2 2 2 2))
  (15 36 3 93 12 256 10 4))

(deftest arith-nary-direct-entries.multiple-value-call-5-to-8
  (list (multiple-value-call #'+ (values 1 2 3 4 5))
        (multiple-value-call #'+ (values 1 2 3 4 5 6 7 8))
        (multiple-value-call #'- (values 10 3 2 1 1))
        (multiple-value-call #'* (values 2 3 2 1 1))
        (multiple-value-call #'/ (values 120 3 2 2 1)))
  (15 36 3 12 10))

(deftest arith-nary-direct-entries.errors-5-to-8
  (list (adn-err (lambda () (funcall *adn-p* 1 2 3 4 'a)))
        (adn-err (lambda () (funcall *adn-p* 1 2 3 4 5 6 7 "x")))
        (adn-err (lambda () (funcall *adn-m* 10 3 2 1 'b)))
        (adn-err (lambda () (funcall *adn-t* 2 3 2 1 'z)))
        (adn-err (lambda () (funcall *adn-d* 1 2 3 4 0))))
  ((:type-error a) (:type-error "x") (:type-error b) (:type-error z) :division-by-zero))

(defvar *adn-sink* nil)

(defun %adn-loop-N (n thunk)
  (dotimes (i n) (setq *adn-sink* (funcall thunk i))))

(defun %adn-alloc5 (n) (%adn-loop-N n (lambda (i) (funcall #'+ i 1 i 2 i))))
(defun %adn-alloc6 (n) (%adn-loop-N n (lambda (i) (funcall #'+ i 1 i 2 i 3))))
(defun %adn-alloc7 (n) (%adn-loop-N n (lambda (i) (funcall #'+ i 1 i 2 i 3 i))))
(defun %adn-alloc8 (n) (%adn-loop-N n (lambda (i) (funcall #'+ i 1 i 2 i 3 i 4))))
(defun %adn-mvc5 (n)
  (%adn-loop-N n (lambda (i) (multiple-value-call #'+ (values i 1 i 2 i)))))

(deftest-compiled-only arith-nary-direct-entries.no-args-array-5-to-8
  (let ((base (min-allocated-bytes
               (lambda () (dotimes (i 1000) (setq *adn-sink* nil))) 5))
        (bad '()))
    (dolist (row `((5 . ,#'%adn-alloc5) (6 . ,#'%adn-alloc6)
                   (7 . ,#'%adn-alloc7) (8 . ,#'%adn-alloc8)
                   (mvc5 . ,#'%adn-mvc5)))
      (funcall (cdr row) 1000)
      (when (> (- (min-allocated-bytes (lambda () (funcall (cdr row) 1000)) 5) base)
               16000)
        (push (car row) bad)))
    (nreverse bad))
  nil)

;; Mixed types through the five-to-eight argument entries: floats, ratios, bignums, complex numbers, signed zeros. The values
;; are those of SBCL.
(deftest arith-nary-direct-entries.mixed-types-5-to-8
  (list (funcall *adn-p* 1 2.5 3 4 5) (funcall *adn-p* 1/2 1/3 1/6 2 0.5d0) (funcall *adn-p* 1 2 3 4 5 6 #c(1 2) 8)
        (funcall *adn-m* 10.5 1/2 2 3 4 5 6) (funcall *adn-m* (expt 10 30) 1 2 3 4 5 6 7)
        (funcall *adn-t* 1/2 2/3 3/4 4 5 6 7 8) (funcall *adn-t* 1.5 2 3 4 5)
        (funcall *adn-t* (expt 10 15) (expt 10 15) 3 4 5 6 7 8)
        (funcall *adn-d* 1.0 2 4 8 16) (funcall *adn-d* 1 2 3 4 5 6 7 8) (funcall *adn-d* 100 #c(1 1) 2 5 1)
        (funcall *adn-p* -0.0 0.0 0 0 0) (funcall *adn-t* -1 0.0 1 1 1) (funcall *adn-p* 1.0f0 2 3 4 5.0d0 6))
  (15.5 3.5d0 #C(30 2) -10.0 999999999999999999999999999972 1680 180.0 20160000000000000000000000000000000
   9.765625e-4 1/40320 #C(5 -5) 0.0 -0.0 21.0d0))
