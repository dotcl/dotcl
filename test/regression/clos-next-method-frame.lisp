;;; A chain of methods that reach each other through CALL-NEXT-METHOD keeps its next-method state in
;;; the frame of the invocation, not in the thread's shared record: the state of an enclosing invocation
;;; is never written, so what it holds is the same after a normal return, a throw or an error. The
;;; answers are those the shared record gave.

(defclass cnf-a () ())
(defclass cnf-b (cnf-a) ())
(defclass cnf-c (cnf-b) ())
(defclass cnf-d (cnf-c) ())
(defvar *cnf-log* nil)
(defun %cnf-note (x) (push x *cnf-log*) nil)

(defgeneric cnf-1 (o))
(defmethod cnf-1 ((o cnf-a)) 1)
(defmethod cnf-1 ((o cnf-b)) (1+ (call-next-method)))
(defmethod cnf-1 ((o cnf-c)) (1+ (call-next-method)))
(defmethod cnf-1 ((o cnf-d)) (1+ (call-next-method)))

(defgeneric cnf-args (o n))
(defmethod cnf-args ((o cnf-a) n) (list :a n))
(defmethod cnf-args ((o cnf-b) n) (list :b n (call-next-method o (* n 10))))
(defmethod cnf-args ((o cnf-c) n) (list :c n (call-next-method)))

(defgeneric cnf-np (o))
(defmethod cnf-np ((o cnf-a)) (list :a (next-method-p)))
(defmethod cnf-np ((o cnf-b)) (list :b (next-method-p) (call-next-method)))
(defmethod cnf-np ((o cnf-c)) (list :c (next-method-p) (call-next-method)))

(defgeneric cnf-none (o))
(defmethod cnf-none ((o cnf-a)) (call-next-method))
(defmethod cnf-none ((o cnf-b)) (list :b (call-next-method)))

(defgeneric cnf-twice (o))
(defmethod cnf-twice ((o cnf-a)) (%cnf-note :a) :a)
(defmethod cnf-twice ((o cnf-b)) (list (call-next-method) (next-method-p) (call-next-method)))

(defgeneric cnf-throw (o))
(defmethod cnf-throw ((o cnf-a)) (throw :cnf-tag :thrown))
(defmethod cnf-throw ((o cnf-b)) (list :b (call-next-method)))
(defmethod cnf-throw ((o cnf-c)) (list :c (call-next-method)))

(defgeneric cnf-err (o))
(defmethod cnf-err ((o cnf-a)) (error "cnf-err"))
(defmethod cnf-err ((o cnf-b)) (list :b (call-next-method)))

(defgeneric cnf-rec (o n))
(defmethod cnf-rec ((o cnf-a) n) (if (<= n 0) 0 (+ 1 (cnf-rec o (1- n)))))
(defmethod cnf-rec ((o cnf-b) n) (+ 10 (call-next-method)))
(defmethod cnf-rec ((o cnf-c) n) (+ 100 (call-next-method)))

(defgeneric cnf-ar (o))
(defmethod cnf-ar ((o cnf-a)) (%cnf-note :p-a) :a)
(defmethod cnf-ar ((o cnf-b)) (%cnf-note :p-b) (list :b (call-next-method)))
(defmethod cnf-ar :around ((o cnf-a)) (%cnf-note :ar-a) (list :ar-a (call-next-method)))
(defmethod cnf-ar :around ((o cnf-c)) (%cnf-note :ar-c) (list :ar-c (call-next-method)))

(defgeneric cnf-escape (o))
(defmethod cnf-escape ((o cnf-a)) :a)
(defmethod cnf-escape ((o cnf-b)) (lambda () (list :b (call-next-method))))

(defgeneric cnf-closure (o))
(defmethod cnf-closure ((o cnf-a)) :a)
(defmethod cnf-closure ((o cnf-b)) (funcall (lambda () (list :b (call-next-method)))))

(defgeneric cnf-cc (o))
(defmethod cnf-cc ((o cnf-a)) (class-name (class-of o)))
(defmethod cnf-cc ((o cnf-b)) (change-class o 'cnf-a) (list :b (call-next-method)))

(defgeneric cnf-sum (o))
(defmethod cnf-sum ((o cnf-a)) 1)
(defmethod cnf-sum ((o cnf-b)) (+ 2 (call-next-method)))
(defgeneric cnf-plus (o) (:method-combination +))
(defmethod cnf-plus + ((o cnf-a)) 1)
(defmethod cnf-plus + ((o cnf-b)) 2)

(defgeneric cnf-outer (o))
(defmethod cnf-outer ((o cnf-a)) (list :outer (progn (catch :cnf-tag (cnf-throw o)) (cnf-ar o))))
(defun cnf-ar-then-throw (c) (cnf-outer c))

(defun %cnf-warm (thunk) (dotimes (i 5) (funcall thunk)) (funcall thunk))
(defmacro %cnf-logged (&body body)
  `(progn (setq *cnf-log* nil) (let ((r (progn ,@body))) (list r (reverse *cnf-log*)))))

(deftest clos-next-method-frame.chain-values
  (let ((a (make-instance 'cnf-a)) (d (make-instance 'cnf-d)) (c (make-instance 'cnf-c)))
    (%cnf-warm (lambda () (cnf-1 a) (cnf-1 c) (cnf-1 d)))
    (list (cnf-1 a) (cnf-1 c) (cnf-1 d) (cnf-sum (make-instance 'cnf-b)) (cnf-plus (make-instance 'cnf-b))))
  (1 3 4 3 3))

(deftest clos-next-method-frame.changed-arguments
  (let ((c (make-instance 'cnf-c)))
    (%cnf-warm (lambda () (cnf-args c 1)))
    (list (cnf-args c 1) (cnf-args c 2)))
  ((:c 1 (:b 1 (:a 10))) (:c 2 (:b 2 (:a 20)))))

(deftest clos-next-method-frame.next-method-p
  (let ((c (make-instance 'cnf-c)) (a (make-instance 'cnf-a)))
    (%cnf-warm (lambda () (cnf-np c) (cnf-np a)))
    (list (cnf-np c) (cnf-np a)))
  ((:c t (:b t (:a nil))) (:a nil)))

(deftest clos-next-method-frame.no-next-method
  (let ((a (make-instance 'cnf-a)) (b (make-instance 'cnf-b)))
    (%cnf-warm (lambda () (ignore-errors (cnf-none a)) (ignore-errors (cnf-none b))))
    (list (handler-case (cnf-none a) (error () :error))
          (handler-case (cnf-none b) (error () :error))
          ;; a failed call leaves the state of the next call alone
          (cnf-1 (make-instance 'cnf-c))))
  (:error :error 3))

(deftest clos-next-method-frame.called-twice
  (let ((b (make-instance 'cnf-b)))
    (%cnf-warm (lambda () (cnf-twice b)))
    (%cnf-logged (cnf-twice b)))
  ((:a t :a) (:a :a)))

(deftest clos-next-method-frame.throw-and-error
  (let ((c (make-instance 'cnf-c)))
    (%cnf-warm (lambda () (catch :cnf-tag (cnf-throw c)) (ignore-errors (cnf-err c))))
    (list (catch :cnf-tag (cnf-throw c))
          (cnf-1 (make-instance 'cnf-d))
          (handler-case (cnf-err (make-instance 'cnf-b)) (error () :error))
          (cnf-np c)
          ;; the throw leaves an enclosing chain's own state in place
          (cnf-ar-then-throw c)))
  (:thrown 4 :error (:c t (:b t (:a nil))) (:outer (:ar-c (:ar-a (:b :a))))))

(deftest clos-next-method-frame.recursion
  (let ((c (make-instance 'cnf-c)))
    (%cnf-warm (lambda () (cnf-rec c 3)))
    (list (cnf-rec c 0) (cnf-rec c 3) (cnf-rec (make-instance 'cnf-a) 4)))
  (110 443 4))

(deftest clos-next-method-frame.around-nesting
  (let ((c (make-instance 'cnf-c)) (a (make-instance 'cnf-a)))
    (%cnf-warm (lambda () (cnf-ar c) (cnf-ar a)))
    (list (%cnf-logged (cnf-ar c)) (%cnf-logged (cnf-ar a))))
  (((:ar-c (:ar-a (:b :a))) (:ar-c :ar-a :p-b :p-a))
   ((:ar-a :a) (:ar-a :p-a))))

(deftest clos-next-method-frame.escaping-and-nested-closures
  (let ((b (make-instance 'cnf-b)))
    (%cnf-warm (lambda () (cnf-closure b)))
    (list (cnf-closure b)
          (funcall (cnf-escape b))
          (funcall (cnf-escape b))))
  ((:b :a) (:b :a) (:b :a)))

(deftest clos-next-method-frame.change-class-in-a-method
  (let ((b (make-instance 'cnf-b)))
    (list (cnf-cc b) (type-of b) (cnf-cc (make-instance 'cnf-a))))
  ((:b cnf-a) cnf-a cnf-a))

(deftest clos-next-method-frame.threads
  (let* ((c (make-instance 'cnf-c))
         (ts (loop repeat 4
                   collect (dotcl:make-thread
                            (lambda () (let ((s 0)) (dotimes (i 2000) (incf s (cnf-1 c))) s))))))
    (mapcar #'dotcl-internal::%thread-join ts))
  (6000 6000 6000 6000))

(defun %cnf-pushes () (dotnet:static "DotCL.Runtime" "NextMethodFramePushes"))
(defun %cnf-bytes () (dotnet:static "System.GC" "GetAllocatedBytesForCurrentThread"))

;; a chain of four methods keeps one state per method run, in its frame
(deftest-compiled-only clos-next-method-frame.one-frame-per-link
  (let ((d (make-instance 'cnf-d)))
    (dotimes (i 10) (cnf-1 d))
    (let ((before (%cnf-pushes)))
      (dotimes (i 100) (cnf-1 d))
      (- (%cnf-pushes) before)))
  400)

(deftest-compiled-only clos-next-method-frame.allocates-nothing
  (let ((d (make-instance 'cnf-d)))
    (dotimes (i 10) (cnf-1 d))
    (< (min-allocated-bytes-logged (lambda () (dotimes (i 1000) (cnf-1 d)))) 2000))
  t)
