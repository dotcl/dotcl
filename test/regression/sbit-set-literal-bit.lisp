;;; (SETF (SBIT V I) 0) and (SETF (SBIT V I) 1) with the literal bit take the raw store; the stores, the
;;; value of the form and the errors (index out of range, an array that is not a simple bit vector) are
;;; those of SBCL.

(defun %sbl-clear (v i) (setf (sbit v i) 0))
(defun %sbl-set (v i) (setf (sbit v i) 1))
(defun %sbl-loop (v n)
  (declare (fixnum n))
  (let ((c 0)) (declare (fixnum c))
    (loop for j of-type fixnum from 0 below n by 3 do (setf (sbit v j) 0) (incf c))
    c))
(defun %sbl-err (thunk) (handler-case (funcall thunk) (type-error () :type-error) (error () :error)))

(deftest sbit-set-literal-bit.stores-and-errors
  (let ((v (make-array 10 :element-type 'bit :initial-element 1))
        (w (make-array 70 :element-type 'bit :initial-element 0)))
    (list (%sbl-clear v 3) (%sbl-set v 3) (%sbl-clear v 9) (coerce v 'list) (%sbl-loop v 10) (coerce v 'list)
          (%sbl-err (lambda () (%sbl-clear v 10))) (%sbl-err (lambda () (%sbl-set v -1)))
          (%sbl-err (lambda () (%sbl-clear (vector 1 2 3) 1))) (%sbl-err (lambda () (%sbl-clear nil 0)))
          (%sbl-err (lambda () (%sbl-clear (make-array 4 :element-type 'bit :adjustable t) 1)))
          (%sbl-err (lambda () (%sbl-clear (make-array 4 :element-type 'bit :fill-pointer 2) 1)))
          (%sbl-err (lambda () (%sbl-clear "abc" 1)))
          (progn (%sbl-set w 64) (%sbl-set w 69) (%sbl-clear w 64) (list (sbit w 64) (sbit w 69) (count 1 w)))))
  (0 1 0 (1 1 1 1 1 1 1 1 1 0) 4 (0 1 1 0 1 1 0 1 1 0)
   :type-error :type-error :type-error :type-error :type-error :type-error :type-error (0 1 1)))
