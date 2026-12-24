;;; A place macro (PUSH, PUSHNEW, POP, INCF, DECF, ROTATEF, SHIFTF, PSETF, REMF) whose place is the
;;; accessor of a :READ-ONLY slot signals UNDEFINED-FUNCTION (the missing SETF function), also when
;;; the structure is a variable of a LET that scalar replacement would take apart. Writable slots work.

(defstruct sro-s (a nil :read-only t) (b 0))
(defstruct (sro-child (:include sro-s)) (c 0))

(defmacro %sro-undefined-p (form)
  `(handler-case (progn (funcall (compile nil '(lambda () ,form))) nil)
     (undefined-function () t)))

(deftest-emitting-only struct-read-only-place-ops.errors
  (list (%sro-undefined-p (let ((s (make-sro-s))) (push 1 (sro-s-a s)) (sro-s-a s)))
        (%sro-undefined-p (let ((s (make-sro-s :a 0))) (incf (sro-s-a s)) (sro-s-a s)))
        (%sro-undefined-p (let ((s (make-sro-s :a 0))) (decf (sro-s-a s)) (sro-s-a s)))
        (%sro-undefined-p (let ((s (make-sro-s :a (list 1)))) (pop (sro-s-a s)) (sro-s-a s)))
        (%sro-undefined-p (let ((s (make-sro-s :a (list 1)))) (pushnew 2 (sro-s-a s)) (sro-s-a s)))
        (%sro-undefined-p (let ((s (make-sro-s :a 1))) (rotatef (sro-s-a s) (sro-s-b s)) (sro-s-a s)))
        (%sro-undefined-p (let ((s (make-sro-s :a 1))) (shiftf (sro-s-a s) 5) (sro-s-a s)))
        (%sro-undefined-p (let ((s (make-sro-s :a 1))) (psetf (sro-s-a s) 5) (sro-s-a s)))
        (%sro-undefined-p (let ((s (make-sro-child))) (push 1 (sro-s-a s)) (sro-s-a s)))
        (%sro-undefined-p (let ((s (make-sro-s :a 1))) (setf (sro-s-a s) 5) (sro-s-a s))))
  (t t t t t t t t t t))

(deftest-emitting-only struct-read-only-place-ops.writable-slots
  (list (funcall (compile nil '(lambda () (let ((s (make-sro-s :a 1 :b 2))) (push 1 (sro-s-b s)) (sro-s-b s)))))
        (funcall (compile nil '(lambda () (let ((s (make-sro-s :a 1 :b 2))) (incf (sro-s-b s) 5) (sro-s-b s)))))
        (funcall (compile nil '(lambda () (let ((s (make-sro-s :a 1 :b 2))) (rotatef (sro-s-b s) (sro-s-b s)) (sro-s-b s)))))
        (funcall (compile nil '(lambda () (let ((s (make-sro-child :a 1 :b 2 :c 3))) (incf (sro-child-c s) 4) (list (sro-s-a s) (sro-s-b s) (sro-child-c s))))))
        (funcall (compile nil '(lambda () (let ((s (make-sro-s :a 1 :b 2))) (list (sro-s-a s) (sro-s-b s)))))))
  ((1 . 2) 7 2 (1 2 7) (1 2)))
