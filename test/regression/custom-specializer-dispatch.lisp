;;; A generic function whose class answers COMPUTE-APPLICABLE-METHODS-USING-CLASSES with
;;; (values nil nil) is dispatched by COMPUTE-APPLICABLE-METHODS on the argument values, and
;;; the answer is not cached under the argument classes: two strings that select different
;;; methods (user-defined specializer objects, as cl-avro's pattern methods are) get them.

(defclass csd-spec (dotcl-mop:specializer)
  ((tag :initarg :tag :reader csd-tag)))
(defclass csd-gf (standard-generic-function) () (:metaclass dotcl-mop:funcallable-standard-class))
(defmethod dotcl-mop:compute-applicable-methods-using-classes ((gf csd-gf) classes)
  (values nil nil))
(defun csd-applicable-p (spec arg)
  (if (typep spec 'csd-spec)
      (equal (csd-tag spec) arg)
      (typep arg spec)))
(defmethod compute-applicable-methods ((gf csd-gf) args)
  (remove-if-not (lambda (m) (every #'csd-applicable-p (dotcl-mop:method-specializers m) args))
                 (dotcl-mop:generic-function-methods gf)))
(defgeneric csd-h (x) (:generic-function-class csd-gf))

(defun csd-add (spec val)
  (let* ((gf #'csd-h)
         (mc (dotcl-mop:generic-function-method-class gf))
         (ml (dotcl-mop:make-method-lambda gf (dotcl-mop:class-prototype mc)
                                           `(lambda (x) (declare (ignorable x)) ',val) nil)))
    (add-method gf (make-instance mc :qualifiers nil :lambda-list '(x) :specializers (list spec)
                                     :function (compile nil ml)))))

;; COMPILE makes the methods, so the test needs the compiler (not the emit-free build).
(deftest-compiled-only custom-specializer-dispatch.values-not-classes
  (progn
    (csd-add (make-instance 'csd-spec :tag "a") :method-a)
    (csd-add (make-instance 'csd-spec :tag "b") :method-b)
    (list (csd-h "a") (csd-h "b") (csd-h "a") (csd-h "b")))
  (:method-a :method-b :method-a :method-b))
