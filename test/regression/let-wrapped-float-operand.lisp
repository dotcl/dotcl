;;; A LET around a single-float operand keeps the typed float path: the LET substitution of the
;;; typed operand folding applies only where its result is an exact fixnum.

(deftype %lwf-index () '(and fixnum unsigned-byte))

(defun %lwf-if-argument (n)
  (labels ((f (i x)
             (declare (type %lwf-index i) (type single-float x))
             (the (values single-float &optional)
                  (if (= i n)
                      x
                      (f (1+ i)
                         (if (> x 100.0)
                             0.0
                             (let ((b 0.5))
                               (let ((p x) (q b))
                                 (values (progn (+ p q)))))))))))
    (f 0 0.0)))

(defun %lwf-sum-argument (n)
  (labels ((f (i x)
             (declare (type %lwf-index i) (type single-float x))
             (the (values single-float &optional)
                  (if (= i n)
                      x
                      (f (1+ i)
                         (let ((a (let ((b 0.5))
                                    (let ((p x) (q b))
                                      (values (progn (* p q)))))))
                           (+ a 1.0)))))))
    (f 0 0.0)))

(deftest let-wrapped-float.values
  (list (%lwf-if-argument 4) (%lwf-if-argument 202) (%lwf-sum-argument 2))
  (2.0 0.0 1.5))

(deftest-compiled-only let-wrapped-float.if-argument-not-boxed
  (< (min-allocated-bytes (lambda () (%lwf-if-argument 100000))) 100000)
  t)

(deftest-compiled-only let-wrapped-float.sum-argument-not-boxed
  (< (min-allocated-bytes (lambda () (%lwf-sum-argument 100000))) 100000)
  t)
