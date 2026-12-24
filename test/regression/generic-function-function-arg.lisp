;;; A generic function dispatching on a plain function argument (a closure, a compiled DEFUN, a builtin) takes its class from a
;;; kept answer instead of CLASS-OF's chain of type tests and a lookup of the class by name (cl-ppcre's SCAN dispatches on its
;;; scanner closure in every call). The class is the same: FUNCTION; a generic function is still STANDARD-GENERIC-FUNCTION.

(defgeneric %gf-kind (x))
(defmethod %gf-kind (x) :t)
(defmethod %gf-kind ((x function)) :function)
(defmethod %gf-kind ((x standard-generic-function)) :standard-generic-function)
(defmethod %gf-kind ((x string)) :string)

(defgeneric %gf-two (f x &key a b))
(defmethod %gf-two ((f function) x &key (a 1) (b 2)) (list :function x a b))
(defmethod %gf-two ((f symbol) x &key (a 1) (b 2)) (list :symbol x a b))

(defun %gf-named (x) x)

(deftest generic-function-arg.class
  (let ((k 3))
    (list (%gf-kind (lambda (y) (+ y k))) (%gf-kind #'%gf-named) (%gf-kind #'car) (%gf-kind #'%gf-kind)
          (%gf-kind #'%gf-two) (%gf-kind "s") (%gf-kind 'sym) (%gf-kind nil)
          (class-name (class-of (lambda (y) y))) (class-name (class-of #'%gf-kind))
          (%gf-two (lambda (y) y) 7) (%gf-two (lambda (y) y) 7 :b 9) (%gf-two 'a 7 :a 5 :b 6)))
  (:function :function :function :standard-generic-function :standard-generic-function :string :t :t
   function standard-generic-function (:function 7 1 2) (:function 7 1 9) (:symbol 7 5 6)))

(deftest generic-function-arg.method-redefined
  (let ((before (%gf-kind (lambda () nil))))
    (defmethod %gf-kind ((x function)) :function-2)
    (let ((after (%gf-kind (lambda () nil))))
      (list before after)))
  (:function :function-2))
