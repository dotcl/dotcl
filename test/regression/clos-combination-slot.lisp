;;; The :before / :after combination of a generic function (and an :around chain over it) runs from the
;;; loose-argument cache and the call-site cache once the classes have been seen, with no argument array
;;; and no trip through the dispatcher. The answers, the order of the effects and the errors are those of
;;; the dispatcher.

(defclass ccs-a () ((x :initform 1 :accessor ccs-x)))
(defclass ccs-b (ccs-a) ())
(defvar *ccs-log* nil)
(defun %ccs-note (x) (push x *ccs-log*) nil)

;; before + after + one primary, none of them using the next-method state
(defgeneric ccs-ba (o))
(defmethod ccs-ba ((o ccs-a)) (%ccs-note :p) :primary)
(defmethod ccs-ba :before ((o ccs-a)) (%ccs-note :before))
(defmethod ccs-ba :after ((o ccs-a)) (%ccs-note :after))

;; after only, values from the primary
(defgeneric ccs-mv (o))
(defmethod ccs-mv ((o ccs-a)) (values 1 2 3))
(defmethod ccs-mv :after ((o ccs-a)) (%ccs-note :after) (values :x :y))

;; two arguments
(defgeneric ccs-2 (o n))
(defmethod ccs-2 ((o ccs-a) n) (list :p n))
(defmethod ccs-2 :before ((o ccs-a) n) (%ccs-note (list :before n)))
(defmethod ccs-2 :after ((o ccs-a) n) (%ccs-note (list :after n)))

;; a primary that uses the next-method state keeps the full protocol
(defgeneric ccs-cnm (o))
(defmethod ccs-cnm ((o ccs-a)) :a)
(defmethod ccs-cnm ((o ccs-b)) (list :b (call-next-method)))
(defmethod ccs-cnm :before ((o ccs-a)) (%ccs-note :before))

;; :around over before / after
(defgeneric ccs-ar (o))
(defmethod ccs-ar ((o ccs-a)) (%ccs-note :p) :primary)
(defmethod ccs-ar :before ((o ccs-a)) (%ccs-note :before))
(defmethod ccs-ar :after ((o ccs-a)) (%ccs-note :after))
(defmethod ccs-ar :around ((o ccs-a)) (%ccs-note :around-a) (list :a (call-next-method)))
(defmethod ccs-ar :around ((o ccs-b)) (%ccs-note :around-b) (list :b (next-method-p) (call-next-method)))

;; :around that changes the arguments of the next method
(defgeneric ccs-args (o n))
(defmethod ccs-args ((o ccs-a) n) (list :p n))
(defmethod ccs-args :before ((o ccs-a) n) (%ccs-note (list :before n)))
(defmethod ccs-args :around ((o ccs-a) n) (list :ar (call-next-method o (* n 10))))

;; :around that does not call the next method
(defgeneric ccs-skip (o))
(defmethod ccs-skip ((o ccs-a)) :never)
(defmethod ccs-skip :before ((o ccs-a)) (%ccs-note :before))
(defmethod ccs-skip :around ((o ccs-a)) :skipped)

(defun %ccs-warm (thunk) (dotimes (i 5) (funcall thunk)) (funcall thunk))

(defmacro %ccs-logged (&body body)
  `(progn (setq *ccs-log* nil) (let ((r (progn ,@body))) (list r (reverse *ccs-log*)))))

(deftest clos-combination-slot.order-and-values
  (let ((a (make-instance 'ccs-a)) (b (make-instance 'ccs-b)))
    (%ccs-warm (lambda () (ccs-ba a) (ccs-ba b) (ccs-2 a 1) (ccs-cnm a) (ccs-cnm b)))
    (list (%ccs-logged (ccs-ba a)) (%ccs-logged (ccs-ba b))
          (%ccs-logged (ccs-2 a 5))
          (%ccs-logged (ccs-cnm b))))
  ((:primary (:before :p :after))
   (:primary (:before :p :after))
   ((:p 5) ((:before 5) (:after 5)))
   ((:b :a) (:before))))

(deftest clos-combination-slot.multiple-values
  (let ((a (make-instance 'ccs-a)))
    (%ccs-warm (lambda () (ccs-mv a)))
    (list (multiple-value-list (ccs-mv a))
          (multiple-value-bind (x y z) (ccs-mv a) (list x y z))
          (ccs-mv a)))
  ((1 2 3) (1 2 3) 1))

(deftest clos-combination-slot.around-chain
  (let ((a (make-instance 'ccs-a)) (b (make-instance 'ccs-b)))
    (%ccs-warm (lambda () (ccs-ar a) (ccs-ar b) (ccs-args a 1) (ccs-skip a)))
    (list (%ccs-logged (ccs-ar a)) (%ccs-logged (ccs-ar b))
          (%ccs-logged (ccs-args a 2)) (%ccs-logged (ccs-skip a))))
  (((:a :primary) (:around-a :before :p :after))
   ((:b t (:a :primary)) (:around-b :around-a :before :p :after))
   ((:ar (:p 20)) ((:before 20)))
   (:skipped nil)))

(deftest clos-combination-slot.methods-added-and-removed
  (progn
  (defgeneric ccs-ch (o))
  (defmethod ccs-ch ((o ccs-a)) :p)
  (defmethod ccs-ch :before ((o ccs-a)) (%ccs-note :b1))
  (let ((a (make-instance 'ccs-a)))
    (%ccs-warm (lambda () (ccs-ch a)))
    (let ((r1 (%ccs-logged (ccs-ch a)))
          (r2 (progn (defmethod ccs-ch :after ((o ccs-a)) (%ccs-note :a1))
                     (%ccs-logged (ccs-ch a))))
          (r3 (progn (defmethod ccs-ch :around ((o ccs-a)) (%ccs-note :ar) (list :ar (call-next-method)))
                     (%ccs-logged (ccs-ch a))))
          (r4 (progn (remove-method #'ccs-ch (find-method #'ccs-ch '(:around) (list (find-class 'ccs-a))))
                     (%ccs-logged (ccs-ch a))))
          (r5 (progn (defmethod ccs-ch :before ((o ccs-a)) (%ccs-note :b2))
                     (%ccs-logged (ccs-ch a))))
          (r6 (progn (remove-method #'ccs-ch (find-method #'ccs-ch '(:before) (list (find-class 'ccs-a))))
                     (remove-method #'ccs-ch (find-method #'ccs-ch '(:after) (list (find-class 'ccs-a))))
                     (%ccs-logged (ccs-ch a)))))
      (list r1 r2 r3 r4 r5 r6))))
  ((:p (:b1))
   (:p (:b1 :a1))
   ((:ar :p) (:ar :b1 :a1))
   (:p (:b1 :a1))
   (:p (:b2 :a1))
   (:p nil)))

(deftest clos-combination-slot.method-redefined
  (progn
  (defgeneric ccs-rd (o))
  (defmethod ccs-rd ((o ccs-a)) :p)
  (defmethod ccs-rd :before ((o ccs-a)) (%ccs-note :one))
  (let ((a (make-instance 'ccs-a)))
    (%ccs-warm (lambda () (ccs-rd a)))
    (let ((r1 (%ccs-logged (ccs-rd a)))
          (r2 (progn (defmethod ccs-rd :before ((o ccs-a)) (%ccs-note :two))
                     (%ccs-logged (ccs-rd a))))
          (r3 (progn (defmethod ccs-rd ((o ccs-a)) :q)
                     (%ccs-logged (ccs-rd a))))
          ;; the new primary uses the next-method state
          (r4 (progn (defmethod ccs-rd ((o ccs-a)) (list :q (next-method-p)))
                     (%ccs-logged (ccs-rd a)))))
      (list r1 r2 r3 r4))))
  ((:p (:one)) (:p (:two)) (:q (:two)) ((:q nil) (:two))))

(deftest clos-combination-slot.class-redefined
  (progn
  (defclass ccs-r () ((v :initform 1 :accessor ccs-rv)))
  (defgeneric ccs-rg (o))
  (defmethod ccs-rg ((o ccs-r)) (ccs-rv o))
  (defmethod ccs-rg :before ((o ccs-r)) (%ccs-note :before))
  (let ((o (make-instance 'ccs-r)))
    (%ccs-warm (lambda () (ccs-rg o)))
    (let ((r1 (%ccs-logged (ccs-rg o))))
      (defclass ccs-r () ((v :initform 2 :accessor ccs-rv) (w :initform 0)))
      (let ((r2 (%ccs-logged (ccs-rg o)))
            (r3 (let ((o2 (make-instance 'ccs-r))) (%ccs-logged (ccs-rg o2)))))
        (defclass ccs-r2 (ccs-r) ())
        (defmethod ccs-rg ((o ccs-r2)) (list :sub (call-next-method)))
        (list r1 r2 r3 (%ccs-logged (ccs-rg (make-instance 'ccs-r2))))))) )
  ((1 (:before)) (1 (:before)) (2 (:before)) ((:sub 2) (:before))))

(deftest clos-combination-slot.eql-specializer
  (progn
  (defgeneric ccs-eq (o))
  (defmethod ccs-eq ((o integer)) :int)
  (defmethod ccs-eq ((o (eql 3))) (list :three (call-next-method)))
  (defmethod ccs-eq :before ((o integer)) (%ccs-note :before))
  (defmethod ccs-eq :after ((o integer)) (%ccs-note :after))
  (%ccs-warm (lambda () (ccs-eq 1) (ccs-eq 3)))
  (list (%ccs-logged (ccs-eq 1)) (%ccs-logged (ccs-eq 3))))
  ((:int (:before :after)) ((:three :int) (:before :after))))

(deftest clos-combination-slot.no-applicable-method
  (progn
  (defgeneric ccs-na (o))
  (defmethod ccs-na ((o ccs-a)) :p)
  (defmethod ccs-na :before ((o ccs-a)) nil)
  (%ccs-warm (lambda () (ccs-na (make-instance 'ccs-a))))
  (list (handler-case (ccs-na 5) (error () :no-method))
        (ccs-na (make-instance 'ccs-b))))
  (:no-method :p))

(deftest clos-combination-slot.unbound-slot-in-aux
  (progn
  (defclass ccs-u () ((s :accessor ccs-us)))
  (defgeneric ccs-ug (o))
  (defmethod ccs-ug ((o ccs-u)) :p)
  (defmethod ccs-ug :before ((o ccs-u)) (ccs-us o))
  (let ((o (make-instance 'ccs-u)))
    (%ccs-warm (lambda () (ignore-errors (ccs-ug o))))
    (list (handler-case (ccs-ug o) (unbound-slot () :unbound))
          (progn (setf (ccs-us o) 1) (ccs-ug o))
          (handler-case (slot-value o 'nope) (error () :missing)))))
  (:unbound :p :missing))

(deftest clos-combination-slot.threads
  (progn
  (defgeneric ccs-th (o))
  (defmethod ccs-th ((o ccs-a)) (ccs-x o))
  (defmethod ccs-th :before ((o ccs-a)) nil)
  (defmethod ccs-th :after ((o ccs-a)) nil)
  (let* ((o (make-instance 'ccs-a))
         (ts (loop repeat 4
                   collect (dotcl:make-thread (lambda () (let ((s 0)) (dotimes (i 2000) (incf s (ccs-th o))) s))))))
    (mapcar #'dotcl-internal::%thread-join ts)))
  (2000 2000 2000 2000))

(defun %ccs-combo-calls () (dotnet:static "DotCL.Runtime" "ComboDispatchCalls"))
(defun %ccs-bytes () (dotnet:static "System.GC" "GetAllocatedBytesForCurrentThread"))

;; a call that finds its method list in the cache does not go through the dispatcher's
;; combination entry again: the combination is in the loose cache
(deftest-compiled-only clos-combination-slot.served-from-the-cache
  (let ((a (make-instance 'ccs-a)))
    (dotimes (i 10) (ccs-ba a) (ccs-2 a 1))
    (let ((before (%ccs-combo-calls)))
      (dotimes (i 1000) (ccs-ba a) (ccs-2 a 1))
      (< (- (%ccs-combo-calls) before) 5)))
  t)

;; an :around chain over before / after runs without an argument array
(defgeneric ccs-arn (o))
(defmethod ccs-arn ((o ccs-a)) 1)
(defmethod ccs-arn :before ((o ccs-a)) nil)
(defmethod ccs-arn :around ((o ccs-a)) (call-next-method))

(deftest-compiled-only clos-combination-slot.around-chain-allocates-nothing
  (let ((a (make-instance 'ccs-a)))
    (dotimes (i 10) (ccs-arn a))
    (< (min-allocated-bytes-logged (lambda () (dotimes (i 1000) (ccs-arn a)))) 2000))
  t)
