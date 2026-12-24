;;; A constant stored into a structure slot whose declared type is a compound type: a constant of the type is stored without the
;;; slot's type check being run, a constant that is not of the type still signals a TYPE-ERROR, and a type naming a predicate
;;; (SATISFIES) is always checked. The answers are those of SBCL.

(defstruct (csc (:constructor make-csc ()))
  (a nil :type (or null fixnum)) (b :x :type (member :x :y :z)) (c nil :type (or null string)) (d 0 :type (integer 0 100))
  (e 2 :type (and fixnum (satisfies evenp))) (f nil :type (or symbol list)) (g 1.5d0 :type (or double-float null)))

(defun %csc-valid (s)
  (list (setf (csc-a s) 5) (setf (csc-a s) nil) (setf (csc-a s) -7) (setf (csc-b s) :y) (setf (csc-c s) "abc") (setf (csc-c s) nil)
        (setf (csc-d s) 100) (setf (csc-d s) 0) (setf (csc-e s) 4) (setf (csc-f s) 'sym) (setf (csc-f s) '(1 2)) (setf (csc-g s) 2.5d0)
        (list (csc-a s) (csc-b s) (csc-c s) (csc-d s) (csc-e s) (csc-f s) (csc-g s))))

(defmacro %csc-bad (form) `(handler-case (progn ,form :stored) (type-error () :type-error)))
(defun %csc-invalid (s)
  (list (%csc-bad (setf (csc-a s) "x")) (%csc-bad (setf (csc-a s) 1.5)) (%csc-bad (setf (csc-b s) :w)) (%csc-bad (setf (csc-b s) 3))
        (%csc-bad (setf (csc-c s) 5)) (%csc-bad (setf (csc-d s) 101)) (%csc-bad (setf (csc-d s) -1))
        (%csc-bad (setf (csc-e s) 3)) (%csc-bad (setf (csc-e s) 4.0)) (%csc-bad (setf (csc-f s) 5)) (%csc-bad (setf (csc-g s) 1))
        (list (csc-a s) (csc-b s) (csc-c s) (csc-d s) (csc-e s) (csc-f s) (csc-g s))))

(deftest struct-compound-slot-constant-store.valid-constants (%csc-valid (make-csc)) (5 NIL -7 :Y "abc" NIL 100 0 4 SYM (1 2) 2.5d0 (-7 :Y NIL 0 4 (1 2) 2.5d0)))
(deftest struct-compound-slot-constant-store.invalid-constants-still-signal
  (let ((s (make-csc))) (%csc-valid s) (%csc-invalid s))
  (:TYPE-ERROR :TYPE-ERROR :TYPE-ERROR :TYPE-ERROR :TYPE-ERROR :TYPE-ERROR :TYPE-ERROR :TYPE-ERROR :TYPE-ERROR :TYPE-ERROR :TYPE-ERROR (-7 :Y NIL 0 4 (1 2) 2.5d0)))
(deftest struct-compound-slot-constant-store.variables
  (let ((s (make-csc)) (k 5) (n nil) (str "q") (bad "z"))
    (list (setf (csc-a s) k) (setf (csc-a s) n) (setf (csc-c s) str) (%csc-bad (setf (csc-a s) bad)) (%csc-bad (setf (csc-c s) k)) (csc-a s) (csc-c s)))
  (5 NIL "q" :TYPE-ERROR :TYPE-ERROR NIL "q"))
