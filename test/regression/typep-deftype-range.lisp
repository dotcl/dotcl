;;; (TYPEP x 'NAME) of a DEFTYPE whose expansion is a type that cannot be taken apart further (an
;;; INTEGER range) is the test of the expansion, as (TYPEP x '(INTEGER 0 255)) is: inline compares,
;;; not the general Runtime.Typep that looks the name up. The same for CHECK-TYPE, which tests with TYPEP.

(setf dotcl:*save-sil* t)

(deftype %tdr-small () '(integer 0 255))
(deftype %tdr-small2 () '%tdr-small)
(deftype %tdr-big () '(integer 18446744073709551616 *))
(deftype %tdr-i64 () '(integer -9223372036854775808 9223372036854775807))

(defun %tdr-p (x) (typep x '%tdr-small))
(defun %tdr-p2 (x) (typep x '%tdr-small2))
(defun %tdr-i64 (x) (typep x '%tdr-i64))
(defun %tdr-big (x) (typep x '%tdr-big))
(defun %tdr-c (x) (check-type x %tdr-small) x)
(defun %tdr-sil (fn) (%flat-text (dotcl:function-sil fn)))

(deftest %tdr-values
  (list (mapcar #'%tdr-p (list 0 255 256 -1 1.5 nil "x" (expt 2 70)))
        (mapcar #'%tdr-p2 (list 0 255 256 -1))
        (mapcar #'%tdr-i64 (list 0 9223372036854775807 9223372036854775808 -9223372036854775808 -9223372036854775809))
        (mapcar #'%tdr-big (list 18446744073709551615 18446744073709551616 (expt 2 100) -1 1.0))
        (handler-case (%tdr-c 256) (type-error () :type-error))
        (%tdr-c 7))
  ((t t nil nil nil nil nil nil) (t t nil nil) (t t nil t nil) (nil t t nil nil) :type-error 7))

(deftest-emitting-only %tdr-sil-takes-the-range-test
  (flet ((typep-call (fn) (and (or (search "Runtime.Typep" (%tdr-sil fn)) (search "Runtime.IsTrueTypep" (%tdr-sil fn))) t))
         (range (fn) (and (search "Runtime.IsFixnumInRange" (%tdr-sil fn)) t)))
    (list (range #'%tdr-p) (typep-call #'%tdr-p)
          (range #'%tdr-p2) (typep-call #'%tdr-p2)
          (range #'%tdr-i64) (typep-call #'%tdr-i64)
          (range #'%tdr-c) (typep-call #'%tdr-c)))
  (t nil t nil t nil t nil))
(setf dotcl:*save-sil* nil)
