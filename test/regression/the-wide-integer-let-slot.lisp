;;; A LET variable bound to (THE (INTEGER LO HI) E) whose bounds do not fit
;;; int64 may hold a bignum: it is not stored in a raw Int64 slot.

(defun twl-a (d)
  (let ((y (the (integer 0 287852848050177735481069840800007) d)))
    (declare (type (integer 0 287852848050177735481069840800007) y))
    (+ y 1)))

(defun twl-b (d)
  (let ((y (the (integer 0 *) d)))
    (declare (type (integer 0 *) y))
    (+ y 1)))

(defun twl-c (d)
  (let ((y (the (integer 0 1208925819614629174706176) (* d 3))))
    (declare (type (integer 0 1208925819614629174706176) y))
    (+ y 1)))

(defun twl-d (d)
  (let ((y (the (integer 0 100) d)))
    (declare (type (integer 0 100) y))
    (+ y 1)))

(deftest the-wide-integer-let-slot.bignum
  (list (twl-a (expt 10 30)) (twl-b (expt 10 30)) (twl-c (expt 10 19)))
  (1000000000000000000000000000001 1000000000000000000000000000001 30000000000000000001))

(deftest the-wide-integer-let-slot.small-values
  (list (twl-a 5) (twl-b 5) (twl-c 5) (twl-d 100))
  (6 6 16 101))
