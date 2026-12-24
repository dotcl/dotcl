;;; INCF / DECF of a structure slot on a variable the body assigns (a LOOP FOR (B . REST) ON variable):
;;; the expansion's LET alias of the variable reads the hoisted slot array too, except where the LET assigns
;;; the variable (in the delta form or after). The expected answers are those of SBCL.

(defstruct (sal (:constructor make-sal (x y z m)))
  (x 0d0 :type double-float) (y 0d0 :type double-float) (z 0d0 :type double-float) (m 0d0 :type double-float))
(defun %sal-loop (l)
  (let ((r nil))
    (loop for (b . rest) on l
          do (incf (sal-x b) (sal-y b)) (decf (sal-z b) (sal-m b)) (incf (sal-m b) 1d0) (decf (sal-y b) 0.5d0)
             (push (list (sal-x b) (sal-y b) (sal-z b) (sal-m b) (length rest)) r))
    (nreverse r)))
(defun %sal-assign-in-delta (a o)
  (let ((b a))
    (incf (sal-x b) (progn (setq b o) 1d0))
    (decf (sal-y b) 2d0) (incf (sal-z b) 3d0) (incf (sal-m b) 4d0)
    (list (list (sal-x a) (sal-y a) (sal-z a) (sal-m a)) (list (sal-x o) (sal-y o) (sal-z o) (sal-m o)))))
(defun %sal-assign-after (a o)
  (let ((b a))
    (incf (sal-x b) 1d0) (incf (sal-y b) 2d0) (incf (sal-z b) 3d0)
    (setq b o)
    (incf (sal-x b) 10d0) (incf (sal-y b) 20d0) (incf (sal-z b) 30d0) (incf (sal-m b) 40d0)
    (list (list (sal-x a) (sal-y a) (sal-z a) (sal-m a)) (list (sal-x o) (sal-y o) (sal-z o) (sal-m o)))))
(defun %sal-wrong-type (l)
  (loop for (b . rest) on l do (incf (sal-x b) 1d0) (incf (sal-y b) 1d0) (incf (sal-z b) 1d0) (incf (sal-m b) 1d0)))
(defun %sal-err (thunk) (handler-case (progn (funcall thunk) :no-error) (type-error (e) (list :type-error (typep (type-error-datum e) 'integer))) (error (e) (type-of e))))

(deftest struct-alias-assigned-source.results
  (list (%sal-loop (list (make-sal 1d0 2d0 3d0 4d0) (make-sal 5d0 6d0 7d0 8d0) (make-sal 9d0 10d0 11d0 12d0)))
        (%sal-assign-in-delta (make-sal 1d0 2d0 3d0 4d0) (make-sal 10d0 20d0 30d0 40d0))
        (%sal-assign-after (make-sal 1d0 2d0 3d0 4d0) (make-sal 10d0 20d0 30d0 40d0))
        (let ((l (list (make-sal 1d0 2d0 3d0 4d0) 5 (make-sal 1d0 1d0 1d0 1d0))))
          (list (%sal-err (lambda () (%sal-wrong-type l))) (sal-x (car l)))))
  (((3d0 1.5d0 -1d0 5d0 2) (11d0 5.5d0 -1d0 9d0 1) (19d0 9.5d0 -1d0 13d0 0))
   ((2d0 2d0 3d0 4d0) (10d0 18d0 33d0 44d0))
   ((2d0 4d0 6d0 4d0) (20d0 40d0 60d0 80d0))
   ((:type-error t) 2d0)))
