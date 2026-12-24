;;; A captured, assigned counter declared with a DEFTYPE name that stands for an integer range
;;; inside 32 bits (ARRAY-INDEX style) keeps a raw long in its cell, as one declared with the
;;; range written out does.

(setf dotcl:*save-sil* t)

(deftype %cdr-index () '(integer 0 (2147483647)))
(deftype %cdr-wide () '(integer 0 (4611686018427387903)))

(defun %cdr-count (needle fn)
  (let ((s (format nil "~S" (dotcl:function-sil fn))) (k 0) (p 0))
    (loop (let ((q (search needle s :start2 p)))
            (if q (progn (incf k) (setq p (+ q 1))) (return k))))))

(defun %cdr-named (n)
  (let ((i 0))
    (declare (%cdr-index i))
    (let ((step (lambda () (incf i))))
      (dotimes (k n) (funcall step))
      i)))

(defun %cdr-wide (n)
  (let ((i 0))
    (declare (%cdr-wide i))
    (let ((step (lambda () (incf i))))
      (dotimes (k n) (funcall step))
      i)))

(deftest captured-counter-deftype-range.values
  (list (%cdr-named 5) (%cdr-named 0) (%cdr-wide 7))
  (5 0 7))

(deftest-emitting-only captured-counter-deftype-range.cell
  (list (plusp (%cdr-count "LongBox" #'%cdr-named))
        (%cdr-count "LongBox" #'%cdr-wide))
  (t 0))
