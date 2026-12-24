;;; A DEFUN (and so a DEFSTRUCT constructor, whose slot initforms are the defaults of its &KEY
;;; parameters) inside a LET closes over the LET's variables: an initializer form of its lambda list
;;; that assigns one of them assigns the variable itself, not a copy.

(deftest defun-default-assigns-outer-variable.defun
  (list (let ((n 0)) (defun %ddao-f1 (&optional (a (incf n))) a) (list (%ddao-f1) (%ddao-f1) n))
        (let ((n 0)) (defun %ddao-f2 (&key (a (incf n))) a) (list (%ddao-f2) (%ddao-f2) n))
        (let ((n 0)) (defun %ddao-f3 (&aux (a (incf n))) a) (list (%ddao-f3) (%ddao-f3) n))
        (let ((n 0)) (defun %ddao-f4 (&optional (a (setq n (+ n 10)))) a) (list (%ddao-f4) (%ddao-f4) n))
        (let ((n 0)) (defun %ddao-f5 (&optional (a (incf n))) (list a n)) (list (%ddao-f5) (%ddao-f5 7) n)))
  ((1 2 2) (1 2 2) (1 2 2) (10 20 20) ((1 1) (7 1) 1)))

(deftest defun-default-assigns-outer-variable.defstruct
  (let ((n 0))
    (defstruct ddao-s (a (incf n)) (b 5))
    (list (ddao-s-a (make-ddao-s)) (ddao-s-a (make-ddao-s)) (ddao-s-a (make-ddao-s :a 100)) n (ddao-s-b (make-ddao-s))))
  (1 2 100 2 5))

(deftest defun-default-assigns-outer-variable.unchanged
  (list (let ((n 5)) (defun %ddao-g1 (&optional (a (+ n 1))) a) (%ddao-g1))
        (let ((n 0)) (defun %ddao-g2 () (incf n)) (list (%ddao-g2) (%ddao-g2) n))
        (progn (defun %ddao-g3 (&optional (a 3)) a) (list (%ddao-g3) (%ddao-g3 4)))
        (let ((n 5)) (defun %ddao-g4 (&optional (n 1)) (incf n)) (list (%ddao-g4) (%ddao-g4 10) n)))
  (6 (1 2 2) (3 4) (2 11 5)))
