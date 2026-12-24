;;; A keyword constructor call whose values are checked against raw slots (fixnum, a range or DEFTYPE of
;;; integers inside int64, double-float, single-float) stores the checked values unboxed: the call is
;;; Runtime.MakeStructRawInline, not the boxed Runtime.MakeStruct2 that tests every raw slot a second time.
;;; The checks are still made, with the same errors.

(setf dotcl:*save-sil* t)

(deftype %scr-small () '(integer 0 100000))
(defstruct (%scr-fix) (a 0 :type fixnum) (b 0 :type fixnum))
(defstruct (%scr-sm) (a 0 :type %scr-small) (b 0 :type (unsigned-byte 8)))
(defstruct (%scr-dbl) (a 0d0 :type double-float) (b 0f0 :type single-float))
(defstruct (%scr-u64) (a 0 :type (unsigned-byte 64)))
(defstruct (%scr-mixed) (a 0 :type fixnum) (b nil :type list) (c 0 :type %scr-small))

(defun %scr-mk-fix (a b) (make-%scr-fix :a a :b b))
(defun %scr-mk-small (a b) (make-%scr-sm :a a :b b))
(defun %scr-mk-dbl (a b) (make-%scr-dbl :a a :b b))
(defun %scr-mk-u64 (a) (make-%scr-u64 :a a))
(defun %scr-mk-mixed (a b c) (make-%scr-mixed :a a :b b :c c))
(defun %scr-sil (fn) (%flat-text (dotcl:function-sil fn)))

(deftest %scr-values
  (list (let ((s (%scr-mk-fix 12345 -7))) (list (%scr-fix-a s) (%scr-fix-b s)))
        (let ((s (%scr-mk-small 100000 255))) (list (%scr-sm-a s) (%scr-sm-b s)))
        (let ((s (%scr-mk-dbl 1.5d0 2.5f0))) (list (%scr-dbl-a s) (%scr-dbl-b s)))
        (%scr-u64-a (%scr-mk-u64 (1- (expt 2 64))))
        (let ((s (%scr-mk-mixed 4611686018427387903 '(x) 100000))) (list (%scr-mixed-a s) (%scr-mixed-b s) (%scr-mixed-c s))))
  ((12345 -7) (100000 255) (1.5d0 2.5f0) 18446744073709551615 (4611686018427387903 (x) 100000)))

(deftest %scr-checks-still-made
  (flet ((err (thunk) (handler-case (progn (funcall thunk) :no-error) (type-error () :type-error))))
    (list (err (lambda () (%scr-mk-fix 1.5 2)))
          (err (lambda () (%scr-mk-fix 1 "x")))
          (err (lambda () (%scr-mk-small 100001 1)))
          (err (lambda () (%scr-mk-small 1 256)))
          (err (lambda () (%scr-mk-dbl 1 2f0)))
          (err (lambda () (%scr-mk-u64 (expt 2 64))))
          (err (lambda () (%scr-mk-mixed 1 5 1)))))
  (:type-error :type-error :type-error :type-error :type-error :type-error :type-error))

(deftest-emitting-only %scr-sil-takes-the-raw-constructor
  (flet ((raw-p (fn) (and (search "Runtime.MakeStructRawInline" (%scr-sil fn)) t))
         (boxed-p (fn) (and (or (search "Runtime.MakeStruct1" (%scr-sil fn)) (search "Runtime.MakeStruct2" (%scr-sil fn)) (search "Runtime.MakeStruct3" (%scr-sil fn))) t)))
    (list (raw-p #'%scr-mk-fix) (boxed-p #'%scr-mk-fix)
          (raw-p #'%scr-mk-small) (boxed-p #'%scr-mk-small)
          (raw-p #'%scr-mk-dbl) (boxed-p #'%scr-mk-dbl)
          (raw-p #'%scr-mk-mixed) (boxed-p #'%scr-mk-mixed)
          (boxed-p #'%scr-mk-u64)))
  (t nil t nil t nil t nil t))
(setf dotcl:*save-sil* nil)
