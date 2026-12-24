;;; FMAKUNBOUND of a generic function removes it for good: a later DEFGENERIC of the same name
;;; makes a new generic function (here with another lambda list), and the old methods are gone
;;; (list-named-class's tests define FROB over and over with different arities).

(deftest fmakunbound-generic-function.redefine-with-other-arity
  (progn
    (eval '(defgeneric %fgf-frob (x)))
    (eval '(defmethod %fgf-frob (x) 42))
    (fmakunbound '%fgf-frob)
    (eval '(defgeneric %fgf-frob (x y)))
    (eval '(defmethod %fgf-frob ((x integer) (y integer)) (+ x y)))
    (prog1 (list (%fgf-frob 1 2)
                 (length (generic-function-methods (fdefinition '%fgf-frob))))
      (fmakunbound '%fgf-frob)))
  (3 1))

(deftest fmakunbound-generic-function.old-methods-gone
  (progn
    (eval '(defgeneric %fgf-g (x)))
    (eval '(defmethod %fgf-g ((x integer)) :int))
    (fmakunbound '%fgf-g)
    (eval '(defgeneric %fgf-g (x)))
    (prog1 (handler-case (%fgf-g 1) (error () :no-applicable-method))
      (fmakunbound '%fgf-g)))
  :no-applicable-method)

(deftest fmakunbound-generic-function.unbound-after
  (progn
    (eval '(defgeneric %fgf-h (x)))
    (fmakunbound '%fgf-h)
    (list (fboundp '%fgf-h)
          (handler-case (funcall '%fgf-h 1) (undefined-function () :undefined))))
  (nil :undefined))

(deftest fmakunbound-generic-function.setf-generic-function
  (progn
    (eval '(defgeneric (setf %fgf-s) (v x)))
    (eval '(defmethod (setf %fgf-s) (v (x cons)) (setf (car x) v)))
    (fmakunbound '(setf %fgf-s))
    (eval '(defgeneric (setf %fgf-s) (v x y)))
    (eval '(defmethod (setf %fgf-s) (v (x cons) (y cons)) (setf (car x) (list v (car y)))))
    (let ((c (list nil)) (d (list :d)))
      (prog1 (progn (funcall (fdefinition '(setf %fgf-s)) 5 c d) (car c))
        (fmakunbound '(setf %fgf-s)))))
  (5 :d))

(deftest fmakunbound-generic-function.ordinary-function-unchanged
  (progn
    (eval '(defun %fgf-plain (x) x))
    (prog1 (list (%fgf-plain 3) (progn (fmakunbound '%fgf-plain) (fboundp '%fgf-plain)))
      (eval '(defun %fgf-plain (x y) (list x y)))
      (fmakunbound '%fgf-plain)))
  (3 nil))
