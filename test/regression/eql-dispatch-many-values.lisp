;;; A generic function that specializes on many EQL values (a type name per method, as cl-store does)
;;; answers each call with the method of the value, in any order of calls, and goes on doing so when
;;; methods are added and removed after the dispatch has been cached.

(defgeneric edm-g (backend kind x))
(defclass edm-backend () ())
(defclass edm-other () ())

(defmacro %edm-define-methods ()
  `(progn
     ,@(loop for i from 0 below 40
             collect `(defmethod edm-g ((b edm-backend) (kind (eql ',(intern (format nil "K~d" i) :keyword))) x)
                        (list :keyword ,i x)))
     (defmethod edm-g ((b edm-backend) (kind (eql 5)) x) (list :fixnum 5 x))
     (defmethod edm-g ((b edm-backend) (kind (eql #\a)) x) (list :char x))
     (defmethod edm-g ((b edm-backend) (kind (eql nil)) x) (list :nil x))
     (defmethod edm-g ((b edm-backend) kind x) (list :default kind x))
     (defmethod edm-g ((b edm-other) kind x) (list :other kind x))))
(%edm-define-methods)

(defun %edm-expected (b kind x)
  (cond ((typep b 'edm-other) (list :other kind x))
        ((and (keywordp kind) (let ((n (position kind (loop for i below 40 collect (intern (format nil "K~d" i) :keyword)))))
                                (and n (list :keyword n x)))))
        ((eql kind 5) (list :fixnum 5 x))
        ((eql kind #\a) (list :char x))
        ((null kind) (list :nil x))
        (t (list :default kind x))))

(deftest eql-dispatch-many-values.every-value-in-a-scrambled-order
  (let ((b (make-instance 'edm-backend)) (o (make-instance 'edm-other)) (bad 0) (n 0)
        (kinds (append (loop for i below 40 collect (intern (format nil "K~d" i) :keyword))
                       (list 5 #\a nil :unknown 6 #\b 5.0d0 "s" 'sym))))
    (dotimes (round 4)
      (dolist (k (if (evenp round) kinds (reverse kinds)))
        (dolist (obj (list b o))
          (incf n)
          (unless (equal (edm-g obj k round) (%edm-expected obj k round)) (incf bad)))))
    (list bad (> n 300)))
  (0 t))

(deftest eql-dispatch-many-values.methods-added-and-removed-after-caching
  (let ((b (make-instance 'edm-backend)))
    (edm-g b :k3 0) (edm-g b :k3 0) (edm-g b :zz 0) (edm-g b :zz 0)
    (defmethod edm-g ((b edm-backend) (kind (eql :zz)) x) (list :added x))
    (let ((after-add (list (edm-g b :zz 1) (edm-g b :k3 1) (edm-g b :other 1))))
      (remove-method #'edm-g (find-method #'edm-g '() (list (find-class 'edm-backend) (list 'eql :zz) t)))
      (list after-add (edm-g b :zz 2) (edm-g b :k3 2))))
  (((:added 1) (:keyword 3 1) (:default :other 1)) (:default :zz 2) (:keyword 3 2)))

(deftest eql-dispatch-many-values.an-eql-method-and-a-class-method-on-the-same-position
  (let ((b (make-instance 'edm-backend)))
    (list (edm-g b 5 0) (edm-g b 6 0) (edm-g b 5 1) (edm-g b 6 1)
          (edm-g b :k39 0) (edm-g b :k0 0)))
  ((:fixnum 5 0) (:default 6 0) (:fixnum 5 1) (:default 6 1) (:keyword 39 0) (:keyword 0 0)))

(deftest eql-dispatch-many-values.dispatch-classes-of-the-common-types
  ;; the argument classes the cache is keyed on: symbols, fixnums, conses, characters, and everything else
  (let ((b (make-instance 'edm-backend)))
    (list (edm-g b '(1 2) 0) (edm-g b 12345 0) (edm-g b #\z 0) (edm-g b 'plain-symbol 0) (edm-g b t 0)
          (edm-g b 1.5d0 0) (first (edm-g b (make-hash-table) 0))))
  ((:default (1 2) 0) (:default 12345 0) (:default #\z 0) (:default plain-symbol 0) (:default t 0)
   (:default 1.5d0 0) :default))
