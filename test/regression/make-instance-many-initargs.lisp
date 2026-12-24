;;; MAKE-INSTANCE with eight or more initargs: a call whose keys come in the order of an earlier call
;;; finds their slots by position. The instance is the one the general path builds, whatever the order,
;;; the duplicates, the initforms, the extra initargs of one slot, or a class redefined between calls.

(defclass mim-c ()
  ((a :initarg :a :initarg :a2 :initform 1 :reader mim-a) (b :initarg :b :initform 2 :reader mim-b)
   (c :initarg :c :reader mim-c-c) (d :initarg :d :initform 4 :reader mim-d) (e :initarg :e :initform 5 :reader mim-e)
   (f :initarg :f :initform 6 :reader mim-f) (g :initarg :g :initform 7 :reader mim-g) (h :initarg :h :initform 8 :reader mim-h)
   (i :initarg :i :initform 9 :reader mim-i) (j :initarg :j :initform 10 :reader mim-j) (k :initform 11 :reader mim-k)))

(defun mim-slots (o)
  (mapcar (lambda (s) (if (slot-boundp o s) (slot-value o s) :unbound)) '(a b c d e f g h i j k)))

(defun mim-ten (x)
  (mim-slots (make-instance 'mim-c :a x :b 20 :c 30 :d 40 :e 50 :f 60 :g 70 :h 80 :i 90 :j 100)))

(defun mim-ten-reordered (x)
  (mim-slots (make-instance 'mim-c :j 100 :i 90 :h 80 :g 70 :f 60 :e 50 :d 40 :c 30 :b 20 :a x)))

(deftest make-instance-many-initargs.orders-and-values
  (list (mim-ten 1) (mim-ten 2) (mim-ten-reordered 3) (mim-ten 4) (mim-ten-reordered 5)
        (mim-slots (make-instance 'mim-c :a 1 :a 5 :b 2 :c 3 :d 4 :e 5 :f 6 :g 7 :h 8 :i nil :j 10))
        (mim-slots (make-instance 'mim-c :a2 7 :b 2 :c 3 :d 4 :e 5 :f 6 :g 7 :h 8 :i 9 :j 10))
        (mim-slots (make-instance 'mim-c :b 2 :c 3 :d 4 :e 5 :f 6 :g 7 :h 8 :i 9 :j 10 :a 0)))
  ((1 20 30 40 50 60 70 80 90 100 11) (2 20 30 40 50 60 70 80 90 100 11) (3 20 30 40 50 60 70 80 90 100 11)
   (4 20 30 40 50 60 70 80 90 100 11) (5 20 30 40 50 60 70 80 90 100 11)
   (1 2 3 4 5 6 7 8 nil 10 11) (7 2 3 4 5 6 7 8 9 10 11) (0 2 3 4 5 6 7 8 9 10 11)))

(deftest make-instance-many-initargs.errors
  (flet ((err (thunk) (handler-case (progn (funcall thunk) :no-error) (error () :error))))
    (list (err (lambda () (make-instance 'mim-c :a 1 :b 2 :c 3 :d 4 :e 5 :f 6 :g 7 :h 8 :i 9 :zz 10)))
          (err (lambda () (make-instance 'mim-c :a 1 :b 2 :c 3 :d 4 :e 5 :f 6 :g 7 :h 8 :i 9)))
          (progn (mim-ten 1) (err (lambda () (make-instance 'mim-c :a 1 :b 2 :c 3 :d 4 :e 5 :f 6 :g 7 :h 8 :i 9 :zz 10))))
          (progn (mim-ten 1) (err (lambda () (make-instance 'mim-c :a 1 :b 2 :c 3 :d 4 :e 5 :f 6 :g 7 :h 8 :i 9 :j))))))
  (:error :no-error :error :error))

(deftest make-instance-many-initargs.class-redefined
  (progn
    (mim-ten 1) (mim-ten 2)
    (defclass mim-r () ((a :initarg :a :initform 1) (b :initarg :b) (c :initarg :c) (d :initarg :d) (e :initarg :e)
                        (f :initarg :f) (g :initarg :g) (h :initarg :h)))
    (flet ((mk (x) (let ((o (make-instance 'mim-r :a x :b 2 :c 3 :d 4 :e 5 :f 6 :g 7 :h 8)))
                     (mapcar (lambda (s) (slot-value o s)) '(a b c d e f g h)))))
      (let ((before (list (mk 1) (mk 2))))
        (defclass mim-r () ((a :initarg :a :initform 1) (b :initarg :c) (c :initarg :b) (d :initarg :d) (e :initarg :e)
                            (f :initarg :f) (g :initarg :g) (h :initarg :h)))
        (append before (list (mk 3))))))
  ((1 2 3 4 5 6 7 8) (2 2 3 4 5 6 7 8) (3 3 2 4 5 6 7 8)))

(deftest make-instance-many-initargs.with-after-method
  (let ((log nil))
    (defclass mim-d () ((a :initarg :a) (b :initarg :b) (c :initarg :c) (d :initarg :d) (e :initarg :e) (f :initarg :f) (g :initarg :g) (h :initarg :h)))
    (defmethod initialize-instance :after ((o mim-d) &key a h &allow-other-keys) (push (list a h) log))
    (dotimes (i 3) (make-instance 'mim-d :a i :b 2 :c 3 :d 4 :e 5 :f 6 :g 7 :h 8))
    (reverse log))
  ((0 8) (1 8) (2 8)))

(defun %mim-hits () (dotnet:static "DotCL.Runtime" "CtorKeySequenceHits"))

(deftest-compiled-only make-instance-many-initargs.keys-found-by-position
  (let ((before (%mim-hits)))
    (dotimes (i 100) (mim-ten i))
    ;; the first call makes the plan and the next the memo; every later one uses it
    (> (- (%mim-hits) before) 90))
  t)
