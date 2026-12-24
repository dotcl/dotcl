;;; (TYPEP x '(INTEGER 0)), (INTEGER * 10), (UNSIGNED-BYTE 64), UNSIGNED-BYTE and the types that
;;; reach past int64 are tested inline: the range test of the part inside int64, and for a bignum
;;; a sign test and a compare. A bignum is tested right, whichever end of the range it is past.

(setf dotcl:*save-sil* t)

(deftype %tio-pos-fix () '(and fixnum (integer 1)))
(defun %tio-nonneg (x) (typep x '(integer 0)))
(defun %tio-pos (x) (typep x '(integer 1)))
(defun %tio-upto10 (x) (typep x '(integer * 10)))
(defun %tio-posfix (x) (typep x '%tio-pos-fix))
(defun %tio-ub64 (x) (typep x '(unsigned-byte 64)))
(defun %tio-ub (x) (typep x 'unsigned-byte))
(defun %tio-huge (x) (typep x '(integer 18446744073709551616 *)))
(defun %tio-neghuge (x) (typep x '(integer * -18446744073709551617)))
(defun %tio-wide (x) (typep x '(integer -18446744073709551616 18446744073709551616)))
(defun %tio-declared (x)
  (declare (fixnum x))
  (list (typep x '(integer * 5)) (typep x '(integer -5 *)) (typep x '(integer 0)) (typep x '(unsigned-byte 64))))
(defun %tio-check (x) (check-type x (integer 0)) x)
(defun %tio-sil (fn) (%flat-text (dotcl:function-sil fn)))

(defparameter %tio-vals
  (list 0 1 -1 10 11 4611686018427387904 9223372036854775807 9223372036854775808 -9223372036854775808
        -9223372036854775809 18446744073709551615 18446744073709551616 -18446744073709551617 (expt 2 200)
        (- (expt 2 200)) 1/2 0.5d0 nil "x"))

(deftest %tio-values
  (flet ((row (f) (mapcar (lambda (x) (and (funcall f x) t)) %tio-vals)))
    (list (row #'%tio-nonneg) (row #'%tio-pos) (row #'%tio-upto10) (row #'%tio-posfix) (row #'%tio-ub64)
          (row #'%tio-ub) (row #'%tio-huge) (row #'%tio-neghuge) (row #'%tio-wide)))
  ((t t nil t t t t t nil nil t t nil t nil nil nil nil nil)
   (nil t nil t t t t t nil nil t t nil t nil nil nil nil nil)
   (t t t t nil nil nil nil t t nil nil t nil t nil nil nil nil)
   (nil t nil t t t t nil nil nil nil nil nil nil nil nil nil nil nil)
   (t t nil t t t t t nil nil t nil nil nil nil nil nil nil nil)
   (t t nil t t t t t nil nil t t nil t nil nil nil nil nil)
   (nil nil nil nil nil nil nil nil nil nil nil t nil t nil nil nil nil nil)
   (nil nil nil nil nil nil nil nil nil nil nil nil t nil t nil nil nil nil)
   (t t t t t t t t t t t t nil nil nil nil nil nil nil)))

(deftest %tio-declared-fixnum
  (mapcar (function %tio-declared) (list 0 5 6 -6 -5 9223372036854775807 -9223372036854775808))
  ((t t t t) (t t t t) (nil t t t) (t nil nil nil) (t t nil nil) (nil t t t) (t nil nil nil)))

(deftest %tio-check-type
  (list (%tio-check 5) (%tio-check (expt 2 100))
        (handler-case (%tio-check -1) (type-error () :type-error))
        (handler-case (%tio-check (- (expt 2 100))) (type-error () :type-error)))
  (5 1267650600228229401496703205376 :type-error :type-error))

(deftest-emitting-only %tio-sil-takes-the-inline-test
  (flet ((typep-call (fn) (and (or (search "Runtime.Typep" (%tio-sil fn)) (search "Runtime.IsTrueTypep" (%tio-sil fn))) t))
         (range (fn) (and (search "Runtime.IsFixnumInRange" (%tio-sil fn)) t)))
    (list (range #'%tio-nonneg) (typep-call #'%tio-nonneg)
          (range #'%tio-upto10) (typep-call #'%tio-upto10)
          (range #'%tio-posfix) (typep-call #'%tio-posfix)
          (range #'%tio-ub64) (typep-call #'%tio-ub64)
          (range #'%tio-ub) (typep-call #'%tio-ub)
          (range #'%tio-check) (typep-call #'%tio-check)))
  (t nil t nil t nil t nil t nil t nil))
(setf dotcl:*save-sil* nil)
