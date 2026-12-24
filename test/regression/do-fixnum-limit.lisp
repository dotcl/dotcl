;;; A DO whose counting variable is stepped by a literal and ended by a comparison with a variable N of no known range:
;;; when N is a fixnum at entry the loop runs with raw int64 counts (a copy of the loop in which N is declared FIXNUM),
;;; otherwise the same loop as before. Every limit (fixnum, bignum, float, ratio, non-number), step form, direction,
;;; assignment of the counter or of N in the body, and a count near the top of the fixnum range gives what SBCL gives.

(defun %dl-sum (n) (let ((s 0)) (do ((i 0 (1+ i))) ((>= i n) s) (setq s (+ s i)))))
(defun %dl-gt (n) (let ((s 0)) (do ((i 0 (1+ i))) ((> i n) s) (setq s (+ s i)))))
(defun %dl-eq (n) (let ((s 0)) (do ((i 0 (1+ i))) ((= i n) s) (setq s (+ s i)))))
(defun %dl-step2 (n) (let ((l '())) (do ((i 1 (+ i 2))) ((>= i n) (nreverse l)) (push i l))))
(defun %dl-down (n) (let ((l '())) (do ((i 10 (1- i))) ((<= i n) (nreverse l)) (push i l))))
(defun %dl-two (n) (do ((i 0 (1+ i)) (c 100 (+ c 3))) ((>= i n) (list i c))))
(defun %dl-body-setq-i (n) (let ((l '())) (do ((i 0 (1+ i))) ((>= i n) (nreverse l)) (push i l) (when (= i 1) (setq i 5)))))
(defun %dl-body-setq-n (n) (let ((l '())) (do ((i 0 (1+ i))) ((>= i n) (nreverse l)) (push i l) (when (= i 2) (setq n 4)))))
(defun %dl-closure-n (n) (let ((l '()) (f (lambda () (setq n 3)))) (do ((i 0 (1+ i))) ((>= i n) (nreverse l)) (push i l) (when (= i 1) (funcall f)))))
(defun %dl-near-max (n) (do ((i (- n 3) (1+ i)) (c 0 (1+ c))) ((>= i n) c)))
(defun %dl-near-max-gt (n) (do ((i (- n 3) (1+ i)) (c 0 (1+ c))) ((> i n) c)))
(defun %dl-result (n) (let ((k 0)) (do ((i 0 (1+ i))) ((>= i n) (list i k)) (incf k 2))))
(defun %dl-aref (v n) (let ((s 0)) (do ((i 0 (1+ i))) ((>= i n) s) (setq s (+ s (aref v i))))))
(defun %dl-all ()
  (let ((v (vector 1 2 3 4 5)))
    (list (mapcar #'%dl-sum (list 0 1 5 100 -3))
          (mapcar #'%dl-gt (list 0 1 5 -1))
          (mapcar #'%dl-eq (list 0 1 5))
          (mapcar #'%dl-step2 (list 0 1 2 8 9))
          (mapcar #'%dl-down (list 10 7 0 -2))
          (mapcar #'%dl-two (list 0 3 7))
          (mapcar #'%dl-body-setq-i (list 0 2 9))
          (mapcar #'%dl-body-setq-n (list 3 6))
          (mapcar #'%dl-closure-n (list 5))
          (list (%dl-near-max 9223372036854775807) (%dl-near-max (- (expt 2 70) 1)) (%dl-near-max 4611686018427387903))
          (list (%dl-near-max-gt 9223372036854775807) (%dl-near-max-gt 4611686018427387903))
          (mapcar #'%dl-result (list 0 3))
          (list (%dl-aref v 5) (handler-case (%dl-aref v 6) (error () :err)))
          ;; limits that are not fixnums
          (list (%dl-sum 5.5d0) (%dl-sum 7/2) (%dl-sum 2.0f0) (%dl-gt 3.5d0) (%dl-step2 6.5d0) (%dl-two 2.5d0)
                (%dl-down -1.5d0) (%dl-down 1/2))
          (list (handler-case (%dl-sum nil) (error () :err)) (handler-case (%dl-sum "x") (error () :err))
                (handler-case (%dl-sum 'a) (error () :err))))))

(deftest do-fixnum-limit.boundaries
  (%dl-all)
  ((0 0 10 4950 0) (0 1 15 0) (0 0 10) (NIL NIL (1) (1 3 5 7) (1 3 5 7))  (NIL (10 9 8) (10 9 8 7 6 5 4 3 2 1) (10 9 8 7 6 5 4 3 2 1 0 -1))  ((0 100) (3 109) (7 121)) (NIL (0 1) (0 1 6 7 8)) ((0 1 2 3) (0 1 2 3))  ((0 1 2)) (3 3 3) (4 4) ((0 0) (3 6)) (15 :ERR)  (15 6 1 6 (1 3 5) (3 109) (10 9 8 7 6 5 4 3 2 1 0 -1) (10 9 8 7 6 5 4 3 2 1))  (:ERR :ERR :ERR)) )
