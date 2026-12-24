;;; The slot type checks of a structure constructor and setter for SIMPLE-STRING, STRUCTURE-OBJECT, CONDITION
;;; and FUNCTION (esrap's result structures declare (or structure-object list string condition),
;;; (or null simple-string) and (or function integer)) answer what TYPEP answers, and a value of another
;;; type is the slot's TYPE-ERROR, with the value as the datum.

(define-condition stc-error (error) ())
(defclass stc-class () ())
(defstruct stc-plain a)
(defstruct (stc-detail (:constructor make-stc-detail (d))) (d nil :type (or structure-object list string condition)))
(defstruct (stc-str (:constructor make-stc-str (s))) (s nil :type (or null simple-string)))
(defstruct (stc-fn (:constructor make-stc-fn (f))) (f nil :type (or function (integer 0 1000))))
(defstruct (stc-cond (:constructor make-stc-cond (c))) (c nil :type condition))
(defstruct (stc-so (:constructor make-stc-so (o))) (o nil :type structure-object))

(defun stc-objects ()
  (list nil t 0 5 1001 -1 1.5d0 'sym :kw #\a "abc" (make-string 3) (coerce "ab" 'simple-base-string)
        (make-array 3 :element-type 'character :adjustable t)
        (make-array 3 :element-type 'character :fill-pointer 2)
        (make-array 3 :element-type 'base-char) #(1 2) (make-array 2 :element-type '(unsigned-byte 8))
        (list 1 2) (cons 1 2) #'car (lambda (x) x) 'car (make-condition 'stc-error) (make-condition 'simple-error)
        (make-instance 'stc-class) (make-stc-plain) (make-stc-str "x") (make-hash-table) (make-string-output-stream)
        (expt 2 70) 1/2))

(defun stc-ok (ctor x)
  (handler-case (progn (funcall ctor x) t)
    (type-error (c) (if (eq (type-error-datum c) x) nil :wrong-datum))))

(deftest slot-type-check-predicates.constructors-agree-with-typep
  (loop for (ctor . type) in `((make-stc-detail . (or structure-object list string condition))
                               (make-stc-str . (or null simple-string))
                               (make-stc-fn . (or function (integer 0 1000)))
                               (make-stc-cond . condition)
                               (make-stc-so . structure-object))
        always (loop for o in (stc-objects)
                     always (eq (stc-ok ctor o) (and (typep o type) t))))
  t)

(deftest slot-type-check-predicates.setters-agree-with-typep
  (let ((d (make-stc-detail nil)) (s (make-stc-str nil)))
    (loop for o in (stc-objects)
          always (and (eq (handler-case (progn (setf (stc-detail-d d) o) t) (type-error () nil))
                          (and (typep o '(or structure-object list string condition)) t))
                      (eq (handler-case (progn (setf (stc-str-s s) o) t) (type-error () nil))
                          (and (typep o '(or null simple-string)) t)))))
  t)

(deftest slot-type-check-predicates.typep-forms-agree
  (loop for o in (stc-objects)
        always (and (eq (and (typep o 'simple-string) t) (and (funcall (lambda (x) (typep x 'simple-string)) o) t))
                    (eq (and (typep o 'structure-object) t) (and (funcall (lambda (x) (if (typep x 'structure-object) t nil)) o) t))
                    (eq (and (typep o 'condition) t) (and (funcall (lambda (x) (if (typep x 'condition) t nil)) o) t))))
  t)

(deftest slot-type-check-predicates.violations-are-type-errors
  (list (stc-ok #'make-stc-detail 5) (stc-ok #'make-stc-detail #\a) (stc-ok #'make-stc-detail (make-instance 'stc-class))
        (stc-ok #'make-stc-str 5) (stc-ok #'make-stc-str (make-array 3 :element-type 'character :adjustable t))
        (stc-ok #'make-stc-fn -1) (stc-ok #'make-stc-fn 1001) (stc-ok #'make-stc-fn "f")
        (stc-ok #'make-stc-cond (make-stc-plain)) (stc-ok #'make-stc-so '(1)))
  (nil nil nil nil nil nil nil nil nil nil))

(deftest slot-type-check-predicates.valid-values-pass
  (list (stc-ok #'make-stc-detail (make-condition 'stc-error)) (stc-ok #'make-stc-detail (make-stc-plain))
        (stc-ok #'make-stc-detail "s") (stc-ok #'make-stc-detail nil) (stc-ok #'make-stc-str nil)
        (stc-ok #'make-stc-str "abc") (stc-ok #'make-stc-fn #'car) (stc-ok #'make-stc-fn 7)
        (stc-ok #'make-stc-cond (make-condition 'simple-error)) (stc-ok #'make-stc-so (make-stc-plain)))
  (t t t t t t t t t t))
