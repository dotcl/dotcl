;;; (TYPEP x 'name) for a DEFTYPE'd name, a range type, or an ordinary CLOS class answers a "no" for a
;;; symbol, a float, a string, a structure or an instance from the built test, without the general
;;; interpretation of the specifier. The answers are the general TYPEP's. The counter reads how often
;;; the general one ran.

(defstruct tdg-st a)
(defstruct (tdg-sub (:include tdg-st)) b)
(defclass tdg-k () ())
(defclass tdg-k2 (tdg-k) ())
(defclass tdg-other () ())
(deftype tdg-small () '(integer 0 100))
(deftype tdg-open () '(integer 0 *))
(deftype tdg-neg-open () '(integer * -5))
(deftype tdg-pair () '(or tdg-small string))
(deftype tdg-class-or () '(or tdg-k symbol))

(defun %tdg-general () (dotnet:static "DotCL.Runtime" "TypepGeneralCallCount"))
(defmacro %tdg-delta (&body body) `(let ((g0 (%tdg-general))) ,@body (- (%tdg-general) g0)))
(defun %tdg-run (n x type) (dotimes (i n) (typep x type)))

(defun %tdg-objects ()
  (list 5 0 100 101 -1 (expt 10 30) (- (expt 10 30)) 1/3 1.5d0 2.5f0 #\a "abc" 'sym nil t (list 1) (vector 1)
        (make-tdg-st) (make-tdg-sub) (make-instance 'tdg-k) (make-instance 'tdg-k2) (make-instance 'tdg-other)
        #'car (make-hash-table) (make-string-output-stream)))

(deftest typep-deftype-and-class.range-deftype-answers
  (mapcar (lambda (o) (list (typep o 'tdg-small) (typep o 'tdg-open) (typep o 'tdg-neg-open) (typep o 'tdg-pair)))
          (list 5 0 100 101 -1 (expt 10 30) (- (expt 10 30)) 1/3 1.5d0 #\a "abc" 'sym nil (list 1)))
  ((t t nil t) (t t nil t) (t t nil t) (nil t nil nil) (nil nil nil nil) (nil t nil nil) (nil nil t nil)
   (nil nil nil nil) (nil nil nil nil) (nil nil nil nil) (nil nil nil t) (nil nil nil nil) (nil nil nil nil)
   (nil nil nil nil)))

(deftest typep-deftype-and-class.class-answers
  (let ((k (make-instance 'tdg-k)) (k2 (make-instance 'tdg-k2)) (o (make-instance 'tdg-other)))
    (list (typep k 'tdg-k) (typep k2 'tdg-k) (typep k 'tdg-k2) (typep o 'tdg-k)
          (typep (make-tdg-st) 'tdg-k) (typep (make-tdg-sub) 'tdg-st) (typep (make-tdg-st) 'tdg-sub)
          (typep 5 'tdg-k) (typep 'sym 'tdg-k) (typep nil 'tdg-k) (typep k 'tdg-class-or) (typep 'sym 'tdg-class-or)
          (typep 5 'tdg-class-or) (typep (make-tdg-st) 'tdg-class-or)))
  (t t nil nil nil t nil nil nil nil t t nil nil))

(deftest typep-deftype-and-class.typecase-order
  (mapcar (lambda (o)
            (typecase o
              (tdg-sub :sub) (tdg-st :st) (tdg-k2 :k2) (tdg-k :k) (tdg-small :small) (tdg-open :open) (tdg-neg-open :neg)
              (string :string) ((member :a :b) :ab) ((eql 7.5d0) :float) (null :null) (symbol :symbol)
              ((and number (satisfies floatp)) :float-any) (t :other)))
          (list (make-tdg-sub) (make-tdg-st) (make-instance 'tdg-k2) (make-instance 'tdg-k) 5 500 -50 "s" :a :c nil 7.5d0 2.5d0 #\x))
  (:sub :st :k2 :k :small :open :neg :string :ab :symbol :null :float :float-any :other))

(deftest typep-deftype-and-class.redefinition
  (progn
    (deftype tdg-redef () '(integer 0 10))
    (let ((a (list (typep 5 'tdg-redef) (typep 50 'tdg-redef) (typep 'x 'tdg-redef))))
      (deftype tdg-redef () '(or symbol (integer 0 100)))
      (append a (list (typep 5 'tdg-redef) (typep 50 'tdg-redef) (typep 'x 'tdg-redef) (typep "s" 'tdg-redef)))))
  (t nil nil t t t nil))

(deftest typep-deftype-and-class.errors
  (list (handler-case (typep 1 'tdg-no-such-type) (error () :error))
        (handler-case (typecase 'x (tdg-no-such-type 1) (t 2)) (error () :error))
        (handler-case (etypecase 1.5 (tdg-small 1) (string 2)) (type-error () :type-error)))
  (:error :error :type-error))

(deftest typep-deftype-and-class.threads
  (let ((ts (loop repeat 4 collect (dotcl:make-thread (lambda () (let ((s 0)) (dotimes (i 3000) (when (typep (if (evenp i) 'sym 50) 'tdg-small) (incf s))) s))))))
    (mapcar #'dotcl-internal::%thread-join ts))
  (1500 1500 1500 1500))

(deftest typep-deftype-and-class.no-answer-from-the-general-typep
  (let* ((objs (list 'sym 1.5d0 "abc" (make-tdg-st) (make-tdg-sub) (make-instance 'tdg-other) (make-instance 'tdg-k2) 5))
         (plain (remove-if (lambda (o) (typep o 'standard-object)) objs)))
    (dolist (o objs) (%tdg-run 3 o 'tdg-small) (%tdg-run 3 o 'tdg-k) (%tdg-run 3 o 'tdg-pair))
    (list (%tdg-delta (dolist (o objs) (%tdg-run 50 o 'tdg-small)))
          (%tdg-delta (dolist (o objs) (%tdg-run 50 o 'tdg-k)))
          (%tdg-delta (dolist (o plain) (%tdg-run 50 o 'tdg-pair)))))
  (0 0 0))
