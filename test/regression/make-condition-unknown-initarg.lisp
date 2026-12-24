;;; MAKE-CONDITION and ERROR with a condition class ignore an initarg the class does not name
;;; (SBCL does); the initargs it does name still work.

(define-condition mcui-c (error) ((a :initarg :a :reader mcui-a) (b :initarg :b :initform 7 :reader mcui-b)))

(deftest make-condition-unknown-initarg.ignored
  (list (typep (make-condition 'simple-error :bogus 1) 'simple-error)
        (typep (make-condition 'mcui-c :a 1 :zzz 2) 'mcui-c)
        (mcui-a (make-condition 'mcui-c :a 5 :zzz 2))
        (handler-case (error 'mcui-c :a 1 :zzz 2) (mcui-c (c) (mcui-a c)))
        (handler-case (error 'simple-error :format-control "x~a" :format-arguments (list 1) :bogus 3)
          (error (c) (princ-to-string c))))
  (t t 5 1 "x1"))

(deftest make-condition-unknown-initarg.known-initargs
  (let ((c (make-condition 'mcui-c :a 1 :b 2)))
    (list (mcui-a c) (mcui-b c) (mcui-b (make-condition 'mcui-c :a 1))))
  (1 2 7))

(deftest make-condition-unknown-initarg.allow-other-keys
  (list (mcui-a (make-condition 'mcui-c :a 1 :allow-other-keys t))
        (mcui-a (make-condition 'mcui-c :a 1 :zzz 2 :allow-other-keys t)))
  (1 1))

(deftest make-condition-unknown-initarg.format-control
  (let ((c (make-condition 'simple-error :format-control "~a-~a" :format-arguments (list 1 2))))
    (list (princ-to-string c) (simple-condition-format-control c)))
  ("1-2" "~a-~a"))

(deftest make-condition-unknown-initarg.make-instance-still-checks
  ;; an ordinary class still rejects an initarg it does not name
  (progn
    (defclass mcui-k () ((x :initarg :x)))
    (list (handler-case (progn (make-instance 'mcui-k :x 1 :bogus 2) :accepted) (error () :error))
          (typep (make-instance 'mcui-k :x 1) 'mcui-k)))
  (:error t))
