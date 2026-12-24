;;; (EQL x 2) as a value (the last arm of an OR, the last arm of the expansion of (TYPEP x '(MEMBER 1 2)), a
;;; function's result) is the same inline compare against an immediate that its test position makes, with T or
;;; NIL after it: not Fixnum.Make of the literal and the general Runtime.Eql.

(setf dotcl:*save-sil* t)

(defun %efv-eql (x) (eql x 2))
(defun %efv-member (x) (typep x '(member 1 2)))
(defun %efv-member8 (x) (typep x '(member 1 2 3 4 5 6 7 8)))
(defun %efv-or (x) (or (eql x 10) (eql 20 x)))
(defun %efv-big (x) (eql x 2147483648))
(defun %efv-sil (fn) (%flat-text (dotcl:function-sil fn)))

(defparameter %efv-vals (list 0 1 2 3 8 10 20 2147483647 2147483648 -2147483649 (expt 2 70) 2.0 2d0 1/2 #\a :k nil))

(deftest %efv-values
  (flet ((row (f) (mapcar (lambda (x) (funcall f x)) %efv-vals)))
    (list (row #'%efv-eql) (row #'%efv-member) (row #'%efv-member8) (row #'%efv-or) (row #'%efv-big)))
  ((nil nil t nil nil nil nil nil nil nil nil nil nil nil nil nil nil)
   (nil t t nil nil nil nil nil nil nil nil nil nil nil nil nil nil)
   (nil t t t t nil nil nil nil nil nil nil nil nil nil nil nil)
   (nil nil nil nil nil t t nil nil nil nil nil nil nil nil nil nil)
   (nil nil nil nil nil nil nil nil t nil nil nil nil nil nil nil nil)))

(deftest-emitting-only %efv-sil-compares-inline
  (flet ((boxed (fn) (and (search "Fixnum.Make" (%efv-sil fn)) t))
         (general (fn) (and (search "\"Runtime.Eql\"" (%efv-sil fn)) t)))
    (list (boxed #'%efv-eql) (general #'%efv-eql)
          (boxed #'%efv-member) (general #'%efv-member)
          (boxed #'%efv-or) (general #'%efv-or)))
  (nil nil nil nil nil nil))
(setf dotcl:*save-sil* nil)
