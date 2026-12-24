;;; SHIFTF reads the old values of all its places and evaluates the new value before it stores
;;; anything, for variables as for any other place.

(deftest shiftf-variables-order.new-value-reads-the-old-variables
  (let ((a 1) (b 1)) (loop repeat 5 collect (shiftf a b (+ a b))))
  (1 1 2 3 5))

(deftest shiftf-variables-order.value-not-used
  (let ((a 1) (b 2)) (shiftf a b (+ a b)) (list a b))
  (2 3))

(deftest shiftf-variables-order.three-variables
  (let ((a 1) (b 2) (c 3)) (list (shiftf a b c (list a b c)) a b c))
  (1 2 3 (1 2 3)))

(deftest shiftf-variables-order.new-value-assigns-a-variable
  (let ((x 1) (y 2)) (list (shiftf x y (setq x 9)) x y))
  (1 2 9))

(defvar *svo-p* 1)
(defvar *svo-q* 1)

(deftest shiftf-variables-order.special-variables
  (let ((*svo-p* 3) (*svo-q* 5))
    (list (shiftf *svo-p* *svo-q* (+ *svo-p* *svo-q*)) *svo-p* *svo-q*))
  (3 5 8))

(defun svo-fib (n)
  (declare (type (integer 0 80) n))
  (let ((a 0) (b 1))
    (declare (type fixnum a b))
    (dotimes (i n a) (shiftf a b (+ a b)))))

(deftest shiftf-variables-order.declared-fixnums
  (list (svo-fib 10) (svo-fib 50))
  (55 12586269025))

(deftest shiftf-variables-order.captured-variables
  (let* ((a 1) (b 1) (next (lambda () (shiftf a b (+ a b)))))
    (loop repeat 5 collect (funcall next)))
  (1 1 2 3 5))

(deftest shiftf-variables-order.walk-a-list
  (let* ((prev nil) (cur (list 1 2 3)))
    (loop while cur do (shiftf prev cur (cdr cur)))
    prev)
  (3))

(deftest shiftf-variables-order.one-variable
  (let ((i 5)) (list (shiftf i (1+ i)) i (shiftf i (progn (setq i 100) 7)) i))
  (5 6 6 7))
