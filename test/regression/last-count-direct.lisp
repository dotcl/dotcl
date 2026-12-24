;;; (LAST list n) with a list and a non-negative fixnum count is a direct runtime call; every
;;; other argument (a negative or non-fixnum count, a non-list) still reaches the library
;;; definition and its errors.

(setf dotcl:*save-sil* t)

(defun %lcd-last (list n) (last list n))

(defun %lcd-outcome (thunk)
  (handler-case (list :value (funcall thunk))
    (type-error (e) (list :type-error (type-error-datum e)))
    (error () (list :error))))

(deftest last-count-direct.counts
  (let ((l (list 1 2 3 4 5)))
    (list (eq (%lcd-last l 0) nil)
          (eq (%lcd-last l 1) (nthcdr 4 l))
          (eq (%lcd-last l 3) (nthcdr 2 l))
          (eq (%lcd-last l 5) l)
          (eq (%lcd-last l 6) l)
          (eq (%lcd-last l 100) l)
          (%lcd-last nil 0) (%lcd-last nil 3)))
  (t t t t t t nil nil))

(deftest last-count-direct.dotted
  (let ((l (list* 1 2 3 'x)))
    (list (eq (%lcd-last l 1) (nthcdr 2 l))
          (eq (%lcd-last l 2) (nthcdr 1 l))
          (eq (%lcd-last l 0) 'x)
          (eq (%lcd-last l 3) l)))
  (t t t t))

(deftest last-count-direct.other-arguments
  (list (%lcd-outcome (lambda () (%lcd-last '(1 2 3) -1)))
        (%lcd-outcome (lambda () (%lcd-last '(1 2 3) 1.5)))
        (%lcd-outcome (lambda () (%lcd-last 7 1)))
        (%lcd-outcome (lambda () (%lcd-last '(1 2 3) (expt 10 30))))
        (%lcd-outcome (lambda () (%lcd-last "abc" 1))))
  ((:type-error -1) (:type-error 1.5) (:type-error 7) (:value (1 2 3)) (:type-error "abc")))

(deftest last-count-direct.evaluators
  (list (eval '(last (list 1 2 3) 2))
        (let ((dotcl:*evaluator-mode* :interpret)) (eval '(last (list 1 2 3) 2)))
        (funcall #'last (list 1 2 3) 2)
        (apply #'last (list (list 1 2 3) 2)))
  ((2 3) (2 3) (2 3) (2 3)))

(deftest-emitting-only last-count-direct.sil
  (and (search "Runtime.LastN" (%flat-text (dotcl:function-sil #'%lcd-last))) t)
  t)
