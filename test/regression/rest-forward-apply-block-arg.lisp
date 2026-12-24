;;; (APPLY F ARG REST) with REST the function's own &REST variable takes the arguments from the
;;; frame's argument array. ARG may leave a BLOCK or a LOOP (RETURN): its code ran with F already
;;; on the evaluation stack, and the LEAVE of the exit emptied it (smithy's MAKE-SERVICE: the
;;; CLR rejected the method with "invalid program").

(defun rfa-loop-arg (&rest r &key traits &allow-other-keys)
  (apply #'list (loop for x in traits do (return x) finally (return 'z)) r))

(defun rfa-block-arg (&rest r &key traits &allow-other-keys)
  (apply #'list (block b (dolist (x traits) (return-from b x)) 'z) r))

(defun rfa-nested (&rest r &key traits)
  (apply #'list
         (loop for (id . nil) in traits
               when (eql id 2) do (return (list :found id))
               finally (return :none))
         r))

(defun rfa-plain (&rest r) (apply #'list (car r) r))

(deftest rest-forward-apply-block-arg.loop
  (rfa-loop-arg :traits '(1 2))
  (1 :traits (1 2)))

(deftest rest-forward-apply-block-arg.loop-finally
  (rfa-loop-arg :traits nil)
  (z :traits nil))

(deftest rest-forward-apply-block-arg.block
  (list (rfa-block-arg :traits '(7)) (rfa-block-arg :traits nil :other 1))
  ((7 :traits (7)) (z :traits nil :other 1)))

(deftest rest-forward-apply-block-arg.destructuring-loop
  (list (rfa-nested :traits '((1) (2) (3))) (rfa-nested :traits '((5))))
  (((:found 2) :traits ((1) (2) (3))) (:none :traits ((5)))))

(deftest rest-forward-apply-block-arg.plain-arg-unchanged
  (rfa-plain 1 2 3)
  (1 1 2 3))

(deftest rest-forward-apply-block-arg.function-evaluated-first
  (let ((log nil))
    (flet ((f (&rest r) (declare (ignorable r)) (apply (progn (push :f log) #'list)
                                                      (block b (push :arg log) (return-from b 1))
                                                      r)))
      (f 2)
      (reverse log)))
  (:f :arg))
