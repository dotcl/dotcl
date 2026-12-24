;;; :DEFAULT-INITARGS whose form is a literal (a number, a keyword, a quoted symbol, NIL / T) are not evaluated
;;; through a thunk for every MAKE-INSTANCE: the plan holds the value. Every other default form still runs once per
;;; instance. The values, the order (a supplied initarg wins), the :AFTER methods that receive the defaulted
;;; initargs, a redefinition that changes the defaults and threads that make instances while it does so are as before.

(require "dotcl-thread")

(defvar *mdi-count* 0)
(defclass mdi-a ()
  ((a :initarg :a :initform :unset :accessor mdi-a)
   (b :initarg :b :initform :unset :accessor mdi-b)
   (c :initarg :c :initform :unset :accessor mdi-c)
   (d :initarg :d :initform :unset :accessor mdi-d)
   (e :initarg :e :initform :unset :accessor mdi-e))
  (:default-initargs :a 9 :b :kw :c 'sym :d (list 1 2) :e (incf *mdi-count*)))

(deftest make-instance-default-initargs-plan.values
  (let ((o1 (make-instance 'mdi-a)) (o2 (make-instance 'mdi-a)))
    (list (list (mdi-a o1) (mdi-b o1) (mdi-c o1) (mdi-d o1))
          (equal (mdi-d o1) '(1 2)) (eq (mdi-d o1) (mdi-d o2))
          (/= (mdi-e o1) (mdi-e o2))))
  ((9 :kw sym (1 2)) t nil t))

(deftest make-instance-default-initargs-plan.supplied-initargs-win
  (let ((o (make-instance 'mdi-a :a 1 :c 3)) (p (make-instance 'mdi-a :b nil)))
    (list (mdi-a o) (mdi-b o) (mdi-c o) (mdi-a p) (mdi-b p)))
  (1 :kw 3 9 nil))

(deftest make-instance-default-initargs-plan.many-calls-same-answers
  (let ((ok t))
    (dotimes (i 2000)
      (let ((o (if (evenp i) (make-instance 'mdi-a) (make-instance 'mdi-a :a i))))
        (unless (and (eql (mdi-a o) (if (evenp i) 9 i)) (eq (mdi-b o) :kw) (eq (mdi-c o) 'sym))
          (setq ok nil))))
    ok)
  t)

(defclass mdi-after ()
  ((seen :initform nil :accessor mdi-seen) (x :initarg :x :initform 0 :accessor mdi-x))
  (:default-initargs :x 5 :unused-key 42))
(defmethod initialize-instance :after ((o mdi-after) &key x unused-key &allow-other-keys)
  (setf (mdi-seen o) (list x unused-key)))

(deftest make-instance-default-initargs-plan.after-methods-receive-the-defaults
  (let ((o (make-instance 'mdi-after)) (p (make-instance 'mdi-after :x 1)))
    (list (mdi-seen o) (mdi-x o) (mdi-seen p) (mdi-x p)))
  ((5 42) 5 (1 42) 1))

(defclass mdi-kid (mdi-a) () (:default-initargs :a 100))

(deftest make-instance-default-initargs-plan.subclass-overrides-and-inherits
  (let ((k (make-instance 'mdi-kid)))
    (list (mdi-a k) (mdi-b k) (mdi-c k)))
  (100 :kw sym))

(defclass mdi-re () ((v :initarg :v :initform :none :accessor mdi-v)) (:default-initargs :v 1))

(deftest make-instance-default-initargs-plan.redefinition-changes-the-defaults
  (let ((log '()))
    (dotimes (i 3) (make-instance 'mdi-re))
    (push (mdi-v (make-instance 'mdi-re)) log)
    (eval '(defclass mdi-re () ((v :initarg :v :initform :none :accessor mdi-v)) (:default-initargs :v 2)))
    (push (mdi-v (make-instance 'mdi-re)) log)
    (eval '(defclass mdi-re () ((v :initarg :v :initform :none :accessor mdi-v))))
    (push (mdi-v (make-instance 'mdi-re)) log)
    (eval '(defclass mdi-re () ((v :initarg :v :initform :none :accessor mdi-v)) (:default-initargs :v 'again)))
    (push (mdi-v (make-instance 'mdi-re)) log)
    (nreverse log))
  (1 2 :none again))

(defclass mdi-t () ((v :initarg :v :initform :none :accessor mdi-t-v)) (:default-initargs :v 1))

(deftest-emitting-only make-instance-default-initargs-plan.threads-make-instances-while-the-defaults-change
  (let* ((stop nil)
         (workers
           (loop for i below 8
                 collect (let ((i i))
                           (dotcl-thread:make-thread
                            (lambda ()
                              (let ((errors 0) (n 0) (odd 0))
                                (loop until stop
                                      do (handler-case
                                             (let ((o (if (evenp i) (make-instance 'mdi-t) (make-instance 'mdi-t :v 0))))
                                               (incf n)
                                               (unless (member (mdi-t-v o) (if (evenp i) '(1 2 3) '(0))) (incf odd)))
                                           (error () (incf errors))))
                                (list errors odd n)))))))
         (redefs 0))
    (dotimes (k 90)
      (eval `(defclass mdi-t () ((v :initarg :v :initform :none :accessor mdi-t-v)
                                 ,@(when (oddp k) '((extra :initform 1))))
               (:default-initargs :v ,(1+ (mod k 3)))))
      (incf redefs)
      (sleep 0.001))
    (setf stop t)
    (let ((results (mapcar #'dotcl-thread:thread-join workers)))
      (list redefs (reduce #'+ results :key #'first) (reduce #'+ results :key #'second)
            (every (lambda (r) (> (third r) 0)) results)
            ;; stopped: the defaults are those of the last definition (k = 89, (1+ (mod 89 3)) = 3)
            (mdi-t-v (make-instance 'mdi-t)))))
  (90 0 0 t 3))

(deftest-compiled-only make-instance-default-initargs-plan.allocation
  ;; a literal default adds no thunk call and no extra array: the instance, its slot vector and the
  ;; effective initargs
  (< (/ (min-allocated-bytes-logged (lambda () (dotimes (i 1000) (make-instance 'mdi-re)))) 1000) 160)
  t)
