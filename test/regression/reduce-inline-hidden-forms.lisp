;;; REDUCE of a literal lambda is opened into a loop only when that cannot be
;;; seen: a RETURN or a closure hidden in a macro, a SPECIAL parameter, a
;;; documentation string and the declared types of the parameters all behave as
;;; in a call of the lambda.

(defmacro %rih-return () '(return :out))
(defvar *%rih-closures* nil)
(defmacro %rih-keep (x) `(push (lambda () ,x) *%rih-closures*))

(defun %rih-exit (v)
  (block nil
    (list (reduce #'(lambda (a e) (if (= e 2) (%rih-return) (+ a e))) v :initial-value 0)
          :more)))

(defun %rih-closure (v)
  (setq *%rih-closures* nil)
  (list (reduce #'(lambda (a e) (%rih-keep a) (+ a e)) v :initial-value 0)
        (mapcar #'funcall *%rih-closures*)))

(defun %rih-peek () (declare (special a)) (if (boundp 'a) a :unbound))
(defun %rih-special (v)
  (reduce #'(lambda (a e) (declare (special a)) (list (%rih-peek) e)) v :initial-value 0))

(defun %rih-type (v initial)
  (handler-case
      (reduce #'(lambda (a e) (declare (type fixnum a)) (+ a e)) v :initial-value initial)
    (type-error () :type-error)))

(defun %rih-doc (v)
  (reduce #'(lambda (a e) "doc" (declare (ignore e)) (1+ a)) v :initial-value 0))

(deftest reduce-inline-hidden-forms
  (list (%rih-exit (vector 1 2 3)) (%rih-closure (vector 1 2 3)) (%rih-special (vector 1 2))
        (%rih-type (vector 1 2) 0) (%rih-type (vector 1 2) 1.5) (%rih-doc (vector 1 2)))
  (:out (6 (3 1 0)) ((0 1) 2) 3 :type-error 2))
