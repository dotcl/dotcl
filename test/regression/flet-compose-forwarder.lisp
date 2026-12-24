;;; A FLET whose function is (funcall F (apply G rest)) over temporaries a macro made (the shape
;;; ALEXANDRIA:COMPOSE gives SERAPEUM:FBIND) is called as (funcall F (funcall G args...)): no
;;; argument array per call. Every other use of such a FLET keeps its meaning.

(defmacro %fcf-with ((f g) &body body)
  (let ((a (gensym "F")) (b (gensym "G")))
    `(let ((,a ,f) (,b ,g))
       (flet ((test (&rest args)
                (declare (dynamic-extent args))
                (funcall ,a (apply ,b args))))
         (declare (inline test))
         ,@body))))

(deftest flet-compose-forwarder.arities
  (%fcf-with (#'1+ #'+)
    (list (test) (test 5) (test 1 2) (test 1 2 3)))
  (1 6 4 7))

(deftest flet-compose-forwarder.rest-empty
  (%fcf-with (#'list #'list)
    (test))
  (nil))

(deftest flet-compose-forwarder.g-multiple-values
  (%fcf-with (#'list #'floor)
    (list (test 7 2) (multiple-value-list (test 7 2))))
  ((3) ((3))))

(deftest flet-compose-forwarder.f-multiple-values
  (%fcf-with (#'floor #'1+)
    (multiple-value-list (test 6)))
  (7 0))

(deftest flet-compose-forwarder.f-one-and-many-args
  (list (%fcf-with (#'abs #'-) (test 3 10))
        (%fcf-with (#'identity #'values) (test 9)))
  (7 9))

(deftest flet-compose-forwarder.evaluation-order
  (let ((log '()))
    (%fcf-with (#'identity #'list)
      (list (test (progn (push 1 log) 1) (progn (push 2 log) 2))
            (reverse log))))
  ((1 2) (1 2)))

(deftest flet-compose-forwarder.escapes-through-sharp-quote
  (%fcf-with (#'1+ #'+)
    (list (funcall #'test 1 2) (mapcar #'test '(1 2 3)) (apply #'test '(4 5))))
  (4 (2 3 4) 10))

(deftest flet-compose-forwarder.test-not-called
  (%fcf-with (#'1+ #'+)
    :unused)
  :unused)

(deftest flet-compose-forwarder.f-and-g-rebound-names
  (let ((f #'1+) (g #'+))
    (%fcf-with (f g)
      (let ((f 100) (g 200))
        (list (test 1 2) f g))))
  (4 100 200))

(deftest flet-compose-forwarder.error-in-g-propagates
  (%fcf-with (#'identity #'car)
    (handler-case (test 5) (type-error () :type-error)))
  :type-error)

(deftest flet-compose-forwarder.apply-form-unchanged
  (let ((a #'+))
    (flet ((test (&rest args) (declare (dynamic-extent args)) (apply a args)))
      (declare (inline test))
      (list (test) (test 1 2 3))))
  (0 6))

(defun %fcf-count (pred list)
  (let ((n 0))
    (%fcf-with (pred #'identity)
      (mapc (lambda (x) (when (test x) (incf n))) list)
      n)))

(deftest-emitting-only flet-compose-forwarder.no-argument-array
  (let ((l (loop for i below 1000 collect i)))
    (%fcf-count #'evenp l)
    (list (%fcf-count #'evenp l)
          (< (min-allocated-bytes (lambda () (dotimes (i 20) (%fcf-count #'evenp l)))) (* 20 1000 8))))
  (500 t))
