;;; MAKE-INSTANCE of a literal class name with literal keywords, none or up to twelve, passes the pairs
;;; as arguments instead of building an argument array, and a class with no slots shares one empty slot
;;; vector. The instances, the order the value forms and the initforms run in, the errors and the
;;; methods that extend INITIALIZE-INSTANCE are the same as with the array.

(defvar *mil-log* nil)
(defun %mil-note (x) (push x *mil-log*) x)

(defclass mil-c ()
  ((a :initarg :a :initarg :a2 :initform :da :accessor mil-a)
   (b :initarg :b :initform :db)
   (c :initarg :c :initform (%mil-note :init-c))
   (d :initarg :d :initform :dd)
   (e :initarg :e)
   (f :initarg :f :initform 6)
   (g :initarg :g :initform 7)
   (h :initarg :h :initform 8)))

(defclass mil-empty () ())
(defclass mil-plain ()
  ((a :initarg :a :initform 1) (b :initarg :b :initform 2) (c :initarg :c :initform 3) (d :initarg :d :initform 4)
   (e :initarg :e :initform 5) (f :initarg :f :initform 6) (g :initarg :g :initform 7) (h :initarg :h :initform 8)))

(defun %mil-slots (o)
  (mapcar (lambda (s) (if (slot-boundp o s) (slot-value o s) :unbound)) '(a b c d e f g h)))

(deftest make-instance-no-args-array.counts
  (list (%mil-slots (make-instance 'mil-c))
        (%mil-slots (make-instance 'mil-c :a 1))
        (%mil-slots (make-instance 'mil-c :a 1 :b 2 :c 3 :d 4))
        (%mil-slots (make-instance 'mil-c :a 1 :b 2 :c 3 :d 4 :e 5 :f 60 :g 70))
        (%mil-slots (make-instance 'mil-c :h 8 :g 7 :f 6 :e 5 :d 4 :c 3 :b 2 :a 1))
        (type-of (make-instance 'mil-empty)))
  ((:da :db :init-c :dd :unbound 6 7 8)
   (1 :db :init-c :dd :unbound 6 7 8)
   (1 2 3 4 :unbound 6 7 8)
   (1 2 3 4 5 60 70 8)
   (1 2 3 4 5 6 7 8)
   mil-empty))

(deftest make-instance-no-args-array.first-initarg-wins
  (list (%mil-slots (make-instance 'mil-c :a 1 :a 2 :b 3 :c 4 :d 5))
        (%mil-slots (make-instance 'mil-c :a2 1 :a 2 :b 3 :c 4 :d 5))
        (%mil-slots (make-instance 'mil-c :b 1 :c 2 :d 3 :a2 4 :a 5)))
  ((1 3 4 5 :unbound 6 7 8) (1 3 4 5 :unbound 6 7 8) (4 1 2 3 :unbound 6 7 8)))

(deftest make-instance-no-args-array.initforms-after-supplied-values
  (progn
    (setq *mil-log* nil)
    (let ((o (make-instance 'mil-c :a (%mil-note 1) :b (%mil-note 2) :d (%mil-note 3) :e (%mil-note 4))))
      (list (%mil-slots o) (reverse *mil-log*)))
    )
  ((1 2 :init-c 3 4 6 7 8) (1 2 3 4 :init-c)))

(deftest make-instance-no-args-array.nil-and-false-values
  (%mil-slots (make-instance 'mil-c :a nil :b nil :c nil :d nil :e nil))
  (nil nil nil nil nil 6 7 8))

(deftest make-instance-no-args-array.twelve-and-more
  (list (length (%mil-slots (make-instance 'mil-c :a 1 :b 2 :c 3 :d 4 :e 5 :f 6 :g 7 :h 8 :a2 9 :a 10 :b 11 :c 12)))
        (%mil-slots (make-instance 'mil-c :a 1 :b 2 :c 3 :d 4 :e 5 :f 6 :g 7 :h 8 :a2 9 :a 10 :b 11 :c 12))
        (%mil-slots (make-instance 'mil-c :a 1 :b 2 :c 3 :d 4 :e 5 :f 6 :g 7 :h 8 :a2 9 :a 10 :b 11 :c 12 :d 13)))
  (8 (1 2 3 4 5 6 7 8) (1 2 3 4 5 6 7 8)))

(deftest make-instance-no-args-array.unknown-and-odd-keys
  (list (handler-case (make-instance 'mil-c :a 1 :b 2 :c 3 :d 4 :zzz 5) (error () :error))
        (handler-case (make-instance 'mil-c :zzz 5) (error () :error))
        (%mil-slots (make-instance 'mil-c :a 1 :b 2 :c 3 :d 4 :zzz 5 :allow-other-keys t))
        (%mil-slots (make-instance 'mil-c :a 1 :b 2 :c 3 :d 4 :allow-other-keys nil))
        ;; a call that failed leaves the next one alone
        (%mil-slots (make-instance 'mil-c :a 1 :b 2 :c 3 :d 4 :e 5)))
  (:error :error (1 2 3 4 :unbound 6 7 8) (1 2 3 4 :unbound 6 7 8) (1 2 3 4 5 6 7 8)))

(deftest make-instance-no-args-array.unbound-slot
  (let ((o (make-instance 'mil-c :a 1 :b 2 :c 3 :d 4 :f 6 :g 7 :h 8)))
    (list (slot-boundp o 'e)
          (handler-case (slot-value o 'e) (unbound-slot () :unbound))
          (progn (setf (slot-value o 'e) 5) (slot-value o 'e))))
  (nil :unbound 5))

;; default-initargs
(defclass mil-d ()
  ((a :initarg :a :initform :da) (b :initarg :b :initform :db) (c :initarg :c) (d :initarg :d) (e :initarg :e))
  (:default-initargs :c (%mil-note :default-c) :d (%mil-note :default-d)))

(deftest make-instance-no-args-array.default-initargs
  (progn
    (setq *mil-log* nil)
    (flet ((slots (o) (mapcar (lambda (s) (slot-value o s)) '(a b c d e))))
      (list (slots (make-instance 'mil-d :e 5))
            (slots (make-instance 'mil-d :a 1 :b 2 :c 3 :d 4 :e 5))
            (slots (make-instance 'mil-d :a 1 :b 2 :c 3 :e 5))
            (reverse *mil-log*))))
  ((:da :db :default-c :default-d 5) (1 2 3 4 5) (1 2 3 :default-d 5) (:default-c :default-d :default-d)))

;; methods on INITIALIZE-INSTANCE and SHARED-INITIALIZE
(defclass mil-e ()
  ((a :initarg :a :initform 0) (b :initarg :b :initform 0) (c :initarg :c :initform 0) (d :initarg :d :initform 0)
   (log :initform nil :accessor mil-e-log)))
(defmethod initialize-instance :after ((o mil-e) &rest initargs &key &allow-other-keys)
  (push (list :after (length initargs)) (mil-e-log o)))
(defmethod shared-initialize :after ((o mil-e) slots &rest initargs &key &allow-other-keys)
  (declare (ignore slots))
  (push (list :shared (length initargs)) (mil-e-log o)))
(defmethod initialize-instance :around ((o mil-e) &rest initargs &key &allow-other-keys)
  (apply #'call-next-method o :d 99 initargs))

(deftest make-instance-no-args-array.initialize-methods
  (let ((o (make-instance 'mil-e :a 1 :b 2 :c 3 :d 4)))
    (list (slot-value o 'a) (slot-value o 'd) (reverse (remove :around (mapcar (lambda (x) (if (consp x) (car x) x)) (mil-e-log o))))))
  (1 99 (:shared :after)))

(deftest make-instance-no-args-array.class-redefined
  (progn
    (defclass mil-r () ((a :initarg :a :initform 1) (b :initarg :b :initform 2) (c :initarg :c :initform 3) (d :initarg :d :initform 4)))
    (flet ((slots (o) (mapcar (lambda (s) (slot-value o s)) '(a b c d))))
      (let ((r1 (slots (make-instance 'mil-r :a 10 :b 20 :c 30 :d 40)))
            (r2 (slots (make-instance 'mil-r :a 10 :b 20 :c 30 :d 40))))
        (defclass mil-r () ((d :initarg :d :initform 4) (c :initarg :c :initform 3) (b :initarg :b :initform 2) (a :initarg :a :initform 1) (z :initarg :z :initform 0)))
        (list r1 r2
              (slots (make-instance 'mil-r :a 10 :b 20 :c 30 :d 40))
              (slot-value (make-instance 'mil-r :a 10 :b 20 :c 30 :z 5) 'z)))))
  ((10 20 30 40) (10 20 30 40) (10 20 30 40) 5))

(defun %mil-bytes () (dotnet:static "System.GC" "GetAllocatedBytesForCurrentThread"))

;; the pairs travel as arguments: what a call allocates is the instance and its slots
(deftest-compiled-only make-instance-no-args-array.ten-initargs-allocate-the-instance-only
  (progn
    (dotimes (i 10) (make-instance 'mil-c :a 1 :b 2 :c 3 :d 4 :e 5 :f 6 :g 7 :h 8 :a2 9 :b 10))
    (< (/ (min-allocated-bytes-logged
           (lambda () (dotimes (i 1000) (make-instance 'mil-c :a 1 :b 2 :c 3 :d 4 :e 5 :f 6 :g 7 :h 8 :a2 9 :b 10))))
          1000.0)
       200))
  t)

(deftest-compiled-only make-instance-no-args-array.no-initargs-allocate-the-instance-only
  (progn
    (dotimes (i 10) (make-instance 'mil-plain) (make-instance 'mil-empty))
    (let ((with-slots-bytes
            (/ (min-allocated-bytes-logged (lambda () (dotimes (i 1000) (make-instance 'mil-plain)))) 1000.0))
          (empty-bytes
            (/ (min-allocated-bytes-logged (lambda () (dotimes (i 1000) (make-instance 'mil-empty)))) 1000.0)))
      (list (< with-slots-bytes 150) (< empty-bytes 50))))
  (t t))
