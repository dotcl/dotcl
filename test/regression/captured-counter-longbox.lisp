;;; A captured, assigned variable declared an integer range inside 32 bits keeps a raw long in its
;;; cell (as a FIXNUM one does), and (SHIFTF var new) on plain variables steps it without boxing.

(setf dotcl:*save-sil* t)

(defun %ccl-count (needle fn)
  (let ((s (format nil "~S" (dotcl:function-sil fn))) (k 0) (p 0))
    (loop (let ((q (search needle s :start2 p)))
            (if q (progn (incf k) (setq p (+ q 1))) (return k))))))

(defun %ccl-make (in)
  (declare (type simple-string in))
  (let ((i 0))
    (declare (type (integer 0 2147483647) i))
    (lambda () (when (< i (length in)) (char in (shiftf i (1+ i)))))))

(defun %ccl-drain (in)
  (let ((step (%ccl-make in)) (acc '()))
    (loop (let ((c (funcall step))) (if c (push c acc) (return))))
    (coerce (nreverse acc) 'string)))

(deftest captured-counter-longbox.values
  (list (%ccl-drain "hello") (%ccl-drain "") (%ccl-drain "x"))
  ("hello" "" "x"))

(deftest captured-counter-longbox.shiftf
  (let ((a 1) (b 2) (c 3))
    (let ((old (shiftf a b c 99)))
      (list old a b c
            (let ((x 5)) (list (shiftf x (+ x 1)) x))
            (let ((y 7)) (list (shiftf y y 5) y)))))
  (1 2 3 99 (5 6) (7 5)))

(deftest-emitting-only captured-counter-longbox.cell
  (list (plusp (%ccl-count "LongBox" #'%ccl-make))
        (%ccl-count "Runtime.Increment" #'%ccl-make))
  (t 0))
