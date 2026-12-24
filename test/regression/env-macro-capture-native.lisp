;;; A closure whose body is an &ENVIRONMENT macro call. The variable analysis expands such a
;;; macro to see which variables the closure really uses, so a loop counter nothing captures
;;; stays a raw machine value, while the free-variable list of the closure itself still names
;;; every variable in sight. The closure must read those through the boxing reference, not
;;; store the raw slot into its environment (it was a NullReferenceException on the first call).

(defvar *emc-sp* 0)

(defmacro %emc-inc (v &environment env)
  (dotcl-cltl2:variable-information v env)
  `(setq ,v (1+ ,v)))

(defmacro %emc-get (v &environment env)
  (dotcl-cltl2:variable-information v env)
  v)

(defmacro %emc-case (name expected form)
  (let ((fn (intern (format nil "%EMC-~A" name))))
    `(progn (defun ,fn () ,form)
            (deftest ,(intern (format nil "EMC.~A" name)) (,fn) ,expected))))

(%emc-case "DOTIMES-INC" 1
  (dotimes (i 1) (let ((x 0) (g nil)) (setq g (lambda () (%emc-inc x))) (funcall g) (return x))))
(%emc-case "DOTIMES-INC-NOSETQ" 1
  (dotimes (i 1) (let ((x 0)) (let ((g (lambda () (%emc-inc x)))) (funcall g) (return x)))))
(%emc-case "DOTIMES-INC-FIXNUM" 1
  (dotimes (i 1) (let ((x 0) (g nil)) (declare (fixnum x)) (setq g (lambda () (%emc-inc x))) (funcall g) (return x))))
(%emc-case "DO-INC" 1
  (do ((i 0 (1+ i))) ((= i 1)) (let ((x 0) (g nil)) (setq g (lambda () (%emc-inc x))) (funcall g) (return x))))
(%emc-case "BLOCK-INC" 1
  (block b (let ((x 0) (g nil)) (setq g (lambda () (%emc-inc x))) (funcall g) (return-from b x))))
(%emc-case "DOTIMES-READS-COUNTER" 6
  (let ((s 0)) (dotimes (i 4) (funcall (lambda () (setq s (+ s (%emc-get i)))))) s))
(%emc-case "DO-READS-COUNTER" 6
  (do ((i 0 (1+ i)) (s 0)) ((= i 4) s) (funcall (lambda () (setq s (+ s (%emc-get i)))))))
(%emc-case "DO-FIXNUM-COUNTER" 6
  (do ((i 0 (1+ i)) (s 0)) ((= i 4) s) (declare (fixnum i s)) (funcall (lambda () (setq s (+ s (%emc-get i)))))))
(%emc-case "LOOP-INC" 4
  (let ((s 0)) (loop for i below 4 do (funcall (lambda () (%emc-inc s)))) s))
(%emc-case "LOOP-READS-COUNTER" 6
  (let ((s 0)) (loop for i from 0 below 4 do (funcall (lambda () (setq s (+ s (%emc-get i)))))) s))
(%emc-case "DOLIST-READS-ELEMENT" 6
  (let ((s 0)) (dolist (x '(1 2 3)) (funcall (lambda () (setq s (+ s (%emc-get x)))))) s))
(%emc-case "NESTED-DOTIMES" 18
  (let ((s 0))
    (dotimes (i 3) (dotimes (j 3) (funcall (lambda () (setq s (+ s (%emc-get i) (%emc-get j)))))))
    s))
(%emc-case "DOUBLE-ACCUMULATOR" 3.0d0
  (let ((x 0d0)) (declare (double-float x))
    (dotimes (i 3) (funcall (lambda () (setq x (+ x (%emc-get i))))))
    x))
(%emc-case "DOUBLE-COUNTER" 3.0d0
  (do ((d 0d0 (+ d 1d0)) (s 0d0)) ((>= d 3d0) s) (declare (double-float d s))
    (funcall (lambda () (setq s (+ s (%emc-get d)))))))
(%emc-case "IGNORABLE-COUNTER" 3
  (let ((total 0))
    (dotimes (i 3) (declare (ignorable i))
      (let ((x 0)) (funcall (lambda () (%emc-inc x))) (setq total (+ total x))))
    total))
(%emc-case "SPECIAL" 7
  (let ((*emc-sp* 5)) (dotimes (i 2) (funcall (lambda () (%emc-inc *emc-sp*)))) *emc-sp*))
(%emc-case "MACROLET" 3
  (let ((x 0)) (macrolet ((m () '(%emc-inc x))) (dotimes (i 3) (funcall (lambda () (m))))) x))
(%emc-case "SYMBOL-MACROLET" 3
  (let ((x 0)) (symbol-macrolet ((y x)) (dotimes (i 3) (funcall (lambda () (%emc-inc y))))) x))
(%emc-case "NOT-CAPTURED" 3
  (let ((x 0)) (dotimes (i 3) (%emc-inc x)) x))
(%emc-case "CAPTURED-NOT-ASSIGNED" 5
  (let ((x 5) (g nil)) (dotimes (i 2) (setq g (lambda () (%emc-get x)))) (funcall g)))
(%emc-case "ASSIGNED-OUTSIDE-CLOSURE" 3
  (let ((x 0) (g nil)) (dotimes (i 3) (setq g (lambda () (%emc-get x))) (setq x (1+ x))) (funcall g)))
