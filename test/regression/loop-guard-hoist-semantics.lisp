;;; LOOP evaluates the values of WITH and the bounds of its FOR clauses inside the loop, in the
;;; order they are written. The expansion that binds them ahead of the loop to keep the counters
;;; raw has to leave alone what depends on that place.

(defvar *lgh-trace* '())

(defun lgh-note (x) (push x *lgh-trace*) x)
(declaim (notinline lgh-note))

(defun lgh-macrolet-start ()
  (macrolet ((cur () 'i))
    (let ((i 100))
      (declare (ignorable i))
      (loop for i from (lgh-note 1) below 4 for j from (cur) below 200 collect (list i j)))))

(defun lgh-symbol-macro-limit ()
  (let ((i 100))
    (declare (ignorable i))
    (symbol-macrolet ((top (+ i 10)))
      (loop for i from (lgh-note 1) below 4 for j from (lgh-note 0) below top collect j))))

(defun lgh-with-return ()
  (list 1 (loop with x = (if (lgh-note nil) 1 (return 5))
                for i from (lgh-note 0) below 3 collect i)))

(defun lgh-bound-return ()
  (block nil
    (list 1 (loop for i from (lgh-note 0) below (if (lgh-note nil) 3 (return 5)) collect i))))

(defun lgh-order ()
  (setq *lgh-trace* '())
  (loop for i from 0 below (the fixnum (lgh-note 3))
        for j from (lgh-note 10) below (lgh-note 20)
        collect (+ i j))
  (reverse *lgh-trace*))

;;; The neighbouring shape that still binds ahead: calls, THE and declared variables.
(defun lgh-plain (start end)
  (declare (fixnum end))
  (loop with step = (lgh-note 1)
        for i from (lgh-note start) below end
        for j from (the fixnum (lgh-note 10)) below (+ end 100) by step
        collect (+ i j)))

(deftest loop-guard-macrolet-start (lgh-macrolet-start) ((1 1) (2 2) (3 3)))
(deftest loop-guard-symbol-macro-limit (lgh-symbol-macro-limit) (0 1 2))
(deftest loop-guard-with-return (lgh-with-return) (1 5))
(deftest loop-guard-bound-return (lgh-bound-return) (1 5))
(deftest loop-guard-evaluation-order (lgh-order) (3 10 20))
(deftest loop-guard-plain-shape (lgh-plain 2 5) (12 14 16))
