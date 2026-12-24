;;; COERCE to a bounded float type signals a type error when the converted value is out of bounds.

(deftest coerce.float-bounds.in-range
  (list (coerce 1/2 '(float 0.0 1.0))
        (coerce 5 '(double-float 0d0 10d0))
        (coerce 2/3 '(double-float * *))
        (coerce 1 '(single-float 0.0 *)))
  (0.5 5.0d0 0.6666666666666666d0 1.0))

(deftest coerce.float-bounds.out-of-range
  (let ((x (funcall (lambda () 5))))
    (list (handler-case (coerce x '(float 0.0 1.0)) (type-error () :err))
          (handler-case (coerce x '(single-float 0.0 1.0)) (type-error () :err))
          (handler-case (coerce x '(double-float -1d0 1d0)) (type-error () :err))))
  (:err :err :err))

(defun cfb-ev (form) (handler-case (eval form) (error () :err)))
(defun cfb-cp (form) (handler-case (funcall (compile nil `(lambda () ,form))) (error () :err)))

;;; A closed bound admits the value exactly on it.
(deftest-emitting-only coerce.float-bounds.closed-edges
  (list (cfb-ev '(coerce 1 '(float 0.0 1.0)))
        (cfb-ev '(coerce 1.0 '(float 0.0 1.0)))
        (cfb-ev '(coerce 0 '(float 0.0 1.0)))
        (cfb-ev '(coerce 0.0 '(float 0.0 1.0))))
  (1.0 1.0 0.0 0.0))

;;; An exclusive bound (0.0) rejects the value on it.
(deftest-emitting-only coerce.float-bounds.open-interval
  (list (cfb-ev '(coerce 0 '(single-float (0.0) 1.0)))
        (cfb-ev '(coerce 0.5 '(single-float (0.0) 1.0)))
        (cfb-ev '(coerce 1 '(single-float 0.0 (1.0)))))
  (:err 0.5 :err))

;;; The source float format changes, the bounds still apply.
(deftest-emitting-only coerce.float-bounds.between-formats
  (list (cfb-ev '(coerce 1.5d0 '(single-float 0.0 1.0)))
        (cfb-ev '(coerce 0.5d0 '(single-float 0.0 1.0)))
        (cfb-ev '(coerce 0.5 '(double-float 0d0 1d0)))
        (cfb-ev '(coerce 2.0 '(double-float 0d0 1d0))))
  (:err 0.5 0.5d0 :err))

(deftest-emitting-only coerce.float-bounds.negative
  (list (cfb-ev '(coerce 0.5 '(float -1.0 1.0)))
        (cfb-ev '(coerce -1 '(float -1.0 1.0)))
        (cfb-ev '(coerce -2 '(float -1.0 1.0)))
        (cfb-ev '(coerce -1.0d0 '(float -1.0 1.0))))
  (0.5 -1.0 :err -1.0d0))

;;; Integer bounds written in a float type.
(deftest-emitting-only coerce.float-bounds.integer-bounds
  (list (cfb-ev '(coerce 3 '(float 0 5)))
        (cfb-ev '(coerce 6 '(float 0 5)))
        (cfb-ev '(coerce 5 '(float 0 5)))
        (cfb-ev '(coerce -1 '(float 0 5))))
  (3.0 :err 5.0 :err))

;;; A literal call is checked in compiled code as it is in EVAL.
(deftest-emitting-only coerce.float-bounds.literal-compiled-and-eval
  (list (cfb-ev '(coerce 5 '(float 0.0 1.0)))
        (cfb-cp '(coerce 5 '(float 0.0 1.0)))
        (cfb-cp '(coerce 1 '(float 0.0 1.0)))
        (cfb-ev '(coerce 1 '(float 0.0 1.0)))
        (cfb-cp '(coerce 5 '(double-float 0d0 1d0)))
        (cfb-cp '(coerce 0.5 '(double-float 0d0 1d0))))
  (:err :err 1.0 1.0 :err 0.5d0))

;;; A (setf name) function name coerces to the function it names.
(deftest coerce.function-setf-name
  (let ((l (list 1)))
    (list (functionp (coerce '(setf car) 'function))
          (funcall (coerce '(setf car) 'function) 9 l)
          (car l)
          (handler-case (coerce '(setf coerce-no-such-fn) 'function) (error () :err))
          (handler-case (coerce '(foo car) 'function) (type-error () :err))
          (functionp (coerce 'car 'function))))
  (t 9 9 :err :err t))
