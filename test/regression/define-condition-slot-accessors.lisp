;;; DEFINE-CONDITION and DEFCLASS slot options (:report, :default-initargs, multiple inheritance, :initarg,
;;; :reader, :writer, :accessor, :allocation :class, :type) and the methods a slot makes: values as in SBCL.

(defun %dct-try (f) (handler-case (multiple-value-list (funcall f)) (error () :error)))
(defmacro %dct-tr (form) `(%dct-try (lambda () ,form)))

(define-condition dct-base (error)
  ((msg :initarg :msg :reader dct-msg :initform "base") (code :initarg :code :accessor dct-code :initform 0))
  (:report (lambda (c s) (format s "base ~a ~a" (dct-msg c) (dct-code c)))))
(define-condition dct-str (dct-base) () (:report "fixed text"))
(defun dct-sym-report (c s) (format s "sym ~a" (dct-code c)))
(define-condition dct-sym (dct-base) () (:report dct-sym-report))
(define-condition dct-w (warning) ((w :initarg :w :writer set-dct-w :reader dct-w :initform 5)))
(define-condition dct-mi (dct-str dct-w) ((extra :initarg :extra :accessor dct-extra)) (:default-initargs :msg "mi" :extra 9))
(define-condition dct-cls (dct-base)
  ((shared :allocation :class :initform 42 :reader dct-shared) (typed :type integer :initarg :typed :initform 1 :accessor dct-typed))
  (:documentation "doc"))
(define-condition dct-norep (dct-base) ())
(define-condition dct-nil (condition) ())

(defclass dct-a1 ()
  ((a :initarg :a :accessor dct-a1-a :initform 1) (b :reader dct-a1-b :initarg :b :initform 2)
   (c :writer set-dct-a1-c :initform 3) (d :reader dct-a1-d1 :reader dct-a1-d2 :initform 4)
   (s :allocation :class :accessor dct-a1-s :initform 0)))
(defclass dct-a2 (dct-a1) ((a :initform 10) (e :accessor dct-a2-e :initarg :e :initform 5)))
(defmethod dct-a1-a :around ((o dct-a1)) (list :around (call-next-method)))
(defmethod (setf dct-a1-a) :before (v (o dct-a1)) (setf (slot-value o 'b) (list :set v)))
(defmethod dct-a1-b ((o dct-a2)) (list :ad2 (call-next-method)))
(defgeneric dct-a3-x (o))
(defmethod dct-a3-x ((o dct-a1)) :generic-first)
(defclass dct-a3 (dct-a1) ((x :reader dct-a3-x :initform :slot)))

(defun dct-conditions ()
  (let ((*print-pretty* nil))
    (prin1-to-string
     (list
      (princ-to-string (make-condition 'dct-base :msg "m" :code 3))
      (princ-to-string (make-condition 'dct-str))
      (princ-to-string (make-condition 'dct-sym :code 8))
      (princ-to-string (make-condition 'dct-mi))
      (let ((c (make-condition 'dct-mi :extra 1 :w 2)))
        (list (dct-extra c) (dct-w c) (dct-msg c) (dct-code c)
              (progn (setf (dct-extra c) 4 (dct-code c) 6) (list (dct-extra c) (dct-code c)))
              (progn (set-dct-w 11 c) (dct-w c))))
      (let ((c (make-condition 'dct-cls)))
        (list (dct-shared c) (dct-typed c) (setf (dct-typed c) 5) (dct-typed c)))
      (list (typep (make-condition 'dct-mi) 'warning) (typep (make-condition 'dct-mi) 'error)
            (typep (make-condition 'dct-mi) 'dct-str) (typep (make-condition 'dct-nil) 'serious-condition))
      (with-output-to-string (s)
        (let ((*print-escape* nil)) (princ (make-condition 'dct-sym :code 1) s)))
      (format nil "~a" (make-condition 'dct-str))
      (handler-case (error 'dct-str :code 7) (dct-base (e) (list (dct-code e) (princ-to-string e))))
      (handler-case (error 'dct-sym :code 2) (error (e) (type-of e)))
      (subseq (mapcar #'class-name (dotcl-mop:class-precedence-list (find-class 'dct-mi))) 0 8)
      (let ((c (make-condition 'dct-mi))) (list (slot-value c 'extra) (slot-boundp c 'extra) (%dct-tr (slot-value c 'nope))))
      (%dct-tr (dct-extra (make-condition 'dct-base)))))))

(defun dct-accessors ()
  (let ((*print-pretty* nil) (o1 (make-instance 'dct-a1)) (o2 (make-instance 'dct-a2)) (o3 (make-instance 'dct-a3)))
    (prin1-to-string
     (list
      (list (dct-a1-a o1) (dct-a1-b o1) (dct-a1-d1 o1) (dct-a1-d2 o1) (dct-a1-s o1))
      (list (dct-a1-a o2) (dct-a1-b o2) (dct-a2-e o2) (dct-a1-s o2))
      (progn (setf (dct-a1-a o1) 7) (list (dct-a1-a o1) (slot-value o1 'a) (slot-value o1 'b)))
      (progn (set-dct-a1-c 33 o1) (slot-value o1 'c))
      (progn (setf (dct-a1-s o1) 99) (list (dct-a1-s o2) (dct-a1-s o1)))
      (progn (incf (dct-a2-e o2) 5) (dct-a2-e o2))
      (list (dct-a3-x o3) (dct-a3-x o1))
      (%dct-tr (dct-a1-a 5)) (%dct-tr (setf (dct-a1-a 5) 1)) (%dct-tr (dct-a2-e o1))
      (%dct-tr (set-dct-a1-c 1 o2)) (%dct-tr (dct-a1-b))))))

(deftest define-condition-slot-accessors.conditions
  (dct-conditions)
  "(\"base m 3\" \"fixed text\" \"sym 8\" \"fixed text\" (1 2 \"mi\" 0 (4 6) 11) (42 1 5 5) (T T T NIL) \"sym 1\" \"fixed text\" (7 \"fixed text\") DCT-SYM (DCT-MI DCT-STR DCT-BASE ERROR SERIOUS-CONDITION DCT-W WARNING CONDITION) (9 T :ERROR) :ERROR)")

(deftest define-condition-slot-accessors.accessors
  (dct-accessors)
  "(((:AROUND 1) 2 4 4 0) ((:AROUND 10) (:AD2 2) 5 0) ((:AROUND 7) 7 (:SET 7)) 33 (99 99) 10 (:SLOT :GENERIC-FIRST) :ERROR :ERROR :ERROR (1) :ERROR)")

;;; A parent that is not defined, or not a condition type, and malformed options are refused at load time.
(deftest-emitting-only define-condition-slot-accessors.refusals
  (list (handler-case (eval '(define-condition dct-bad (no-such-parent-xyz) ())) (program-error () :program-error))
        (handler-case (eval '(define-condition dct-bad2 (standard-object) ())) (type-error () :type-error))
        (handler-case (eval '(define-condition dct-bad3 (error) () (:report "a") (:report "b"))) (program-error () :program-error))
        (handler-case (eval '(define-condition dct-bad4 (error) ((a :initarg)))) (program-error () :program-error))
        (handler-case (eval '(define-condition dct-bad5 (error) () (:default-initargs :a))) (program-error () :program-error))
        (find-class 'dct-bad nil)
        (find-class 'dct-bad2 nil))
  (:program-error :type-error :program-error :program-error :program-error nil nil))

;;; The methods of a DEFCLASS slot's :accessor, :reader and :writer are located at the DEFCLASS, as when each was a DEFMETHOD.
(deftest define-condition-slot-accessors.definition-sources
  (list (mapcar (lambda (name) (and (dotcl:definition-sources name) t))
                '(dct-a1-a dct-a1-b dct-a1-d1 set-dct-a1-c dct-a2-e dct-a3-x))
        (and (dotcl:definition-sources 'dct-a1-a) t))
  ((t t t t t t) t))
