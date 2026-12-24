;;; A DEFUN whose parameters are all declared FIXNUM and whose body returns a FIXNUM is compiled as a
;;; native method for up to four parameters; with more it must be an ordinary direct method. Five to
;;; eight parameters of fixnum, double-float and mixed kinds all run and return the right values.

(defun %tdm-f4 (a b c d) (declare (fixnum a b c d)) (the fixnum (+ a d)))
(defun %tdm-f5 (a b c d e) (declare (fixnum a b c d e)) (the fixnum (+ a e)))
(defun %tdm-f6 (a b c d e f) (declare (fixnum a b c d e f)) (the fixnum (+ a f)))
(defun %tdm-f7 (a b c d e f g) (declare (fixnum a b c d e f g)) (the fixnum (+ a g)))
(defun %tdm-f8 (a b c d e f g h) (declare (fixnum a b c d e f g h)) (the fixnum (+ a h)))
(defun %tdm-f5-all (a b c d e) (declare (fixnum a b c d e)) (the fixnum (+ a b c d e)))
(defun %tdm-f6-rec (n a b c d e) (declare (fixnum n a b c d e))
  (the fixnum (if (<= n 0) (+ a e) (%tdm-f6-rec (1- n) a b c d (+ e 1)))))
(defun %tdm-d5 (a b c d e) (declare (double-float a b c d e)) (the double-float (+ a e)))
(defun %tdm-m5 (a b c d e) (declare (fixnum a c e) (double-float b d)) (+ a (floor b) c (floor d) e))
(defun %tdm-m6 (a b c d e f) (declare (fixnum a b c d e) (double-float f)) (the double-float (+ a f)))

(deftest typed-defun-many-fixnum-params.values
  (list (%tdm-f4 1 2 3 4) (%tdm-f5 1 2 3 4 5) (%tdm-f6 1 2 3 4 5 6) (%tdm-f7 1 2 3 4 5 6 7)
        (%tdm-f8 1 2 3 4 5 6 7 8) (%tdm-f5-all 1 2 3 4 5) (%tdm-f6-rec 3 1 2 3 4 5)
        (%tdm-d5 1d0 2d0 3d0 4d0 5d0) (%tdm-m5 1 2.5d0 3 4.5d0 5) (%tdm-m6 1 2 3 4 5 6.5d0))
  (5 6 7 8 9 15 9 6d0 15 7.5d0))

(deftest typed-defun-many-fixnum-params.through-funcall-and-apply
  (list (funcall '%tdm-f5 1 2 3 4 5) (apply '%tdm-f6 '(1 2 3 4 5 6)) (funcall #'%tdm-f7 1 2 3 4 5 6 7)
        (handler-case (funcall '%tdm-f5 1 2 3 4 "x") (type-error () :type-error)))
  (6 7 8 :type-error))
