;;; DEFCLASS used to register the class and only THEN set its :DEFAULT-INITARGS (a second step of its expansion).
;;; Redefining a class meant it had no defaults for a moment, and a MAKE-INSTANCE of another thread in that moment built
;;; an instance whose slot kept its initform: the default was missing (thousands of instances in a few million with
;;; eight threads and 300 redefinitions). The defaults now belong to the class object when it is registered: no
;;; instance may lack one, however the class is named and whatever else is passed.

(require "dotcl-thread")

(defclass mird-t () ((v :initarg :v :initform :none :accessor mird-v)
                     (w :initarg :w :initform :none :accessor mird-w))
  (:default-initargs :v 1 :w 10))

(defun mird-count (redefs kind)
  (let* ((stop nil)
         (workers
           (loop for i below 8
                 collect (let ((i i))
                           (dotcl-thread:make-thread
                            (lambda ()
                              (let ((missing 0) (errors 0) (n 0) (bad-supplied 0))
                                (loop until stop
                                      do (handler-case
                                             (let ((o (ecase kind
                                                        (:plain (make-instance 'mird-t))
                                                        (:symbol-from-variable (make-instance (intern "MIRD-T" :cl-user)))
                                                        (:one-initarg (make-instance 'mird-t :w 5))
                                                        (:supplied (make-instance 'mird-t :v 0 :w 0)))))
                                               (incf n)
                                               (case kind
                                                 (:supplied (unless (and (eql (mird-v o) 0) (eql (mird-w o) 0)) (incf bad-supplied)))
                                                 (:one-initarg (unless (eql (mird-w o) 5) (incf bad-supplied))
                                                  (when (eq (mird-v o) :none) (incf missing)))
                                                 (t (when (or (eq (mird-v o) :none) (eq (mird-w o) :none)) (incf missing)))))
                                           (error () (incf errors))))
                                (list n missing errors bad-supplied i)))))))
         (counts nil))
    (dotimes (k redefs)
      (eval `(defclass mird-t () ((v :initarg :v :initform :none :accessor mird-v)
                                  (w :initarg :w :initform :none :accessor mird-w)
                                  ,@(when (oddp k) '((extra :initform 1))))
               (:default-initargs :v ,(1+ (mod k 3)) :w ,(+ 10 (mod k 2))))))
    (setf stop t)
    (setq counts (mapcar #'dotcl-thread:thread-join workers))
    (list (reduce #'+ counts :key #'second) (reduce #'+ counts :key #'third) (reduce #'+ counts :key #'fourth)
          (every (lambda (c) (> (first c) 0)) counts))))

(deftest-emitting-only make-instance-redefinition-defaults.no-default-is-missing-plain
  (mird-count 200 :plain)
  (0 0 0 t))

(deftest-emitting-only make-instance-redefinition-defaults.no-default-is-missing-class-from-a-variable
  (mird-count 200 :symbol-from-variable)
  (0 0 0 t))

(deftest-emitting-only make-instance-redefinition-defaults.one-initarg-and-supplied-ones
  (list (mird-count 200 :one-initarg) (mird-count 200 :supplied))
  ((0 0 0 t) (0 0 0 t)))

(deftest make-instance-redefinition-defaults.sequential-redefinition-keeps-the-defaults
  (let ((log '()))
    (dotimes (k 4)
      (eval `(defclass mird-s () ((v :initarg :v :initform :none :accessor mird-sv))
               (:default-initargs :v ,k)))
      (push (mird-sv (make-instance 'mird-s)) log))
    (eval '(defclass mird-s () ((v :initarg :v :initform :none :accessor mird-sv))))
    (push (mird-sv (make-instance 'mird-s)) log)
    (nreverse log))
  (0 1 2 3 :none))

(defclass mird-base () ((a :initarg :a :initform :none :accessor mird-a)) (:default-initargs :a :base))
(defclass mird-kid (mird-base) ((b :initform 0)))

(deftest make-instance-redefinition-defaults.a-subclass-sees-a-redefined-superclass-default
  (let ((log '()))
    (push (mird-a (make-instance 'mird-kid)) log)
    (eval '(defclass mird-base () ((a :initarg :a :initform :none :accessor mird-a)) (:default-initargs :a :base2)))
    (push (mird-a (make-instance 'mird-kid)) log)
    (push (mird-a (make-instance 'mird-base)) log)
    (nreverse log))
  (:base :base2 :base2))

(deftest make-instance-redefinition-defaults.the-expansion-sets-defaults-before-registering
  ;; the DEFCLASS expansion passes the defaults to the class object that %REGISTER-CLASS installs
  (let ((s (prin1-to-string (macroexpand-1 '(defclass mird-x () ((v :initarg :v)) (:default-initargs :v 1))))))
    (list (and (search "%WITH-DEFAULT-INITARGS" s) t)
          (null (search "%SET-CLASS-DEFAULT-INITARGS" s))))
  (t t))
