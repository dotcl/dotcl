;;; A STANDARD-METHOD made with :LAMBDA-LIST has its required and optional parameters
;;; counted apart: the parameter after &OPTIONAL is not a required one.

(defgeneric mmllo-gf (x a &optional b))

(deftest make-method-lambda-list-optional.added
  (progn
    (add-method #'mmllo-gf
                (make-instance 'standard-method
                               :qualifiers nil
                               :function (lambda (args next) (declare (ignore next)) (list :m args))
                               :lambda-list '(x a &optional b)
                               :specializers (list (find-class t) (find-class t))))
    (mmllo-gf 1 2))
  (:m (1 2)))

(defgeneric mmllo-gf2 (x &optional y))

(deftest make-method-lambda-list-optional.generic-and-method
  (progn
    (add-method #'mmllo-gf2
                (make-instance 'standard-method
                               :qualifiers nil
                               :function (lambda (args next) (declare (ignore next)) (list :n args))
                               :lambda-list '(x &optional (y 1))
                               :specializers (list (find-class t))))
    (mmllo-gf2 5 6))
  (:n (5 6)))
