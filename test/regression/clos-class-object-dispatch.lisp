;;; Generic functions called with a class metaobject, and CLASS-NAME, from compiled code.

(defclass cod-meta (standard-class) ())
(defclass cod-plain () ())
(defclass cod-special () () (:metaclass cod-meta))
(defstruct cod-struct a)

(defgeneric cod-kind (c))
(defmethod cod-kind (c) (declare (ignore c)) :other)
(defmethod cod-kind ((c standard-class)) :standard)
(defmethod cod-kind ((c built-in-class)) :built-in)
(defmethod cod-kind ((c structure-class)) :structure)
(defmethod cod-kind ((c cod-meta)) (list :meta (call-next-method)))

(defun cod-kind-n (c n)
  (let ((r nil)) (dotimes (i n r) (setq r (cod-kind c)))))

(defun cod-counter () (dotcl::%clos-counter 0))
(defun cod-name-counter () (dotcl::%clos-counter 1))

(defun cod-name-n (c n)
  (let ((r nil)) (dotimes (i n r) (setq r (class-name c)))))

(deftest clos-class-object-dispatch.methods-by-metaclass
  (list (cod-kind (find-class 'cod-plain))
        (cod-kind (find-class 'integer))
        (cod-kind (find-class 'cod-struct))
        (cod-kind (find-class 'cod-special))
        (cod-kind 3)
        (cod-kind (find-class 'cod-plain))
        (mapcar #'cod-kind (list (find-class 'cod-special) (find-class 'cod-plain) (find-class 'string))))
  (:standard :built-in :structure (:meta :standard) :other :standard
   ((:meta :standard) :standard :built-in)))

(deftest-emitting-only clos-class-object-dispatch.one-site-fills-once
  (progn (cod-kind-n (find-class 'cod-plain) 1)
         (let ((before (cod-counter)))
           (list (cod-kind-n (find-class 'cod-plain) 1000) (if (plusp (dotcl::%clos-counter 2)) 0 (- (cod-counter) before)))))
  (:standard 0))

(deftest-emitting-only clos-class-object-dispatch.site-sees-two-metaclasses
  (progn
    (dotimes (i 50)
      (cod-kind-n (find-class 'cod-plain) 1)
      (cod-kind-n (find-class 'cod-special) 1))
    (list (cod-kind-n (find-class 'cod-special) 1) (cod-kind-n (find-class 'cod-plain) 1)))
  ((:meta :standard) :standard))

(deftest clos-class-object-dispatch.method-added-and-removed
  (let ((c (find-class 'cod-plain)))
    (cod-kind-n c 10)
    (defmethod cod-kind ((c cod-plain)) :never-used-for-a-class-object)
    (let ((a (cod-kind-n c 10)))
      (defmethod cod-kind ((c standard-class)) :redefined)
      (let ((b (cod-kind-n c 10)))
        (defmethod cod-kind ((c standard-class)) :standard)
        (list a b (cod-kind-n c 10)))))
  (:standard :redefined :standard))

(deftest clos-class-object-dispatch.class-name-values
  (list (class-name (find-class 'cod-plain))
        (class-name (find-class 'integer))
        (class-name (find-class 'cod-struct))
        (class-name (find-class 'cod-special))
        (handler-case (class-name 3) (type-error () :type-error))
        (let ((c (defclass cod-renamed () ())))
          (setf (class-name c) 'cod-renamed-2)
          (prog1 (class-name c) (setf (class-name c) 'cod-renamed))))
  (cod-plain integer cod-struct cod-special :type-error cod-renamed-2))

(deftest-emitting-only clos-class-object-dispatch.class-name-takes-the-direct-path
  (progn (cod-name-n (find-class 'cod-plain) 1)
         (let ((before (cod-name-counter)))
           (list (cod-name-n (find-class 'cod-plain) 1000) (- (cod-name-counter) before))))
  (cod-plain 0))

(defclass cod-meta2 (standard-class) ())
(defclass cod-named () () (:metaclass cod-meta2))

(deftest clos-class-object-dispatch.class-name-method-added-and-removed
  (let ((c (find-class 'cod-named)))
    (cod-name-n c 10)
    (defmethod class-name ((c cod-meta2)) :special-name)
    (let ((a (cod-name-n c 10)) (plain (cod-name-n (find-class 'cod-plain) 10)))
      (remove-method #'class-name (find-method #'class-name nil (list (find-class 'cod-meta2))))
      (list a plain (cod-name-n c 10))))
  (:special-name cod-plain cod-named))
