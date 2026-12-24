;;; The CALL-NEXT-METHOD and NEXT-METHOD-P closures a method body takes as values (#'call-next-method,
;;; #'next-method-p) keep their meaning: arguments, next-method-p, extent past the method, errors.

(defgeneric cnmc-g (x y))
(defmethod cnmc-g ((x integer) y) (list :integer x y))
(defmethod cnmc-g ((x number) y) (list :number x y))
(defvar *cnmc-saved* nil)
(defmethod cnmc-g ((x fixnum) y)
  (let ((next (function call-next-method)) (has (function next-method-p)))
    (setq *cnmc-saved* (list next has x y))
    (list :fixnum (funcall has) (funcall next))))

(deftest captured-next-method.same-arguments
  (cnmc-g 5 :a)
  (:fixnum t (:integer 5 :a)))

(deftest captured-next-method.explicit-arguments
  (let ((next (list nil)))
    (defmethod cnmc-g ((x (eql 77)) y) (funcall (function call-next-method) 77 :b))
    (cnmc-g 77 :a))
  (:fixnum t (:integer 77 :b)))

(deftest captured-next-method.extent-past-the-method
  (progn (cnmc-g 9 :z)
         (destructuring-bind (next has x y) *cnmc-saved*
           (declare (ignore x y))
           (list (funcall has) (funcall next))))
  (t (:integer 9 :z)))

(deftest captured-next-method.later-call-does-not-disturb-the-saved-ones
  (progn (cnmc-g 1 :first)
         (let ((saved *cnmc-saved*))
           (cnmc-g 2 :second)
           (list (funcall (first saved)) (funcall (first *cnmc-saved*)))))
  ((:integer 1 :first) (:integer 2 :second)))

(defgeneric cnmc-h (x))
(defmethod cnmc-h ((x integer)) :base)
(defmethod cnmc-h ((x (eql 3))) (list (funcall (function next-method-p)) (funcall (function call-next-method))))
(defmethod cnmc-h ((x (eql 4))) (list (funcall (function next-method-p)) (funcall (function call-next-method))))
(defgeneric cnmc-last (x))
(defmethod cnmc-last ((x integer)) (list (funcall (function next-method-p))))

(deftest captured-next-method.next-method-p-values
  (list (cnmc-h 3) (cnmc-h 4) (cnmc-last 1))
  ((t :base) (t :base) (nil)))

(defgeneric cnmc-no-next (x))
(defmethod cnmc-no-next ((x integer)) (funcall (function call-next-method)))

(deftest captured-next-method.no-next-method-error
  (handler-case (cnmc-no-next 1) (error () :error))
  :error)
