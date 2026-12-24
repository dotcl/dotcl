(require "dotcl-thread")
;;; The next-method state of an invocation that holds its arguments in an array (an :around method of
;;; INITIALIZE-INSTANCE / SHARED-INITIALIZE, a &rest or &key method, CALL-NEXT-METHOD with arguments) lives in
;;; the frame of that invocation and is gone when the call returns.

(defvar *acs-log* nil)
(defclass acs-a () ((x :initarg :x :initform 0 :accessor acs-x)))
(defclass acs-b (acs-a) ())
(defmethod initialize-instance :around ((o acs-a) &rest r &key &allow-other-keys)
  (push (list :around-a (next-method-p)) *acs-log*) (apply #'call-next-method o r))
(defmethod initialize-instance :around ((o acs-b) &key &allow-other-keys)
  (push :around-b *acs-log*) (call-next-method))

(deftest acs.make-instance-arounds
  (progn (setq *acs-log* nil)
         (let ((o (make-instance 'acs-b :x 5)))
           (list (acs-x o) (reverse *acs-log*))))
  (5 (:around-b (:around-a t))))

(deftest acs.make-instance-repeated
  (let ((s 0))
    (dotimes (i 200) (incf s (acs-x (make-instance 'acs-b :x i))))
    s)
  19900)

(defgeneric acs-k (x &key y))
(defmethod acs-k ((x acs-a) &key (y 1)) (list :a y))
(defmethod acs-k ((x acs-b) &key (y 2)) (cons :b (call-next-method x :y (* 10 y))))

(deftest acs.cnm-with-arguments
  (list (acs-k (make-instance 'acs-b) :y 3) (acs-k (make-instance 'acs-a) :y 4))
  ((:b :a 30) (:a 4)))

;; A closure over CALL-NEXT-METHOD made inside an array-path invocation still works after it returned.
(defvar *acs-saved* nil)
(defmethod initialize-instance :around ((o acs-b) &key &allow-other-keys)
  (setq *acs-saved* (lambda () (call-next-method)))
  (call-next-method))

(deftest acs.closure-after-return
  (progn (make-instance 'acs-b :x 7)
         (let ((o (make-instance 'acs-b :x 8)))
           (funcall *acs-saved*)
           (acs-x o)))
  8)

;; A throw through an array-path invocation leaves the next call with its own state.
(defmethod acs-k :around ((x acs-b) &key y) (if (eql y :throw) (throw :acs-tag :thrown) (call-next-method)))

(deftest acs.throw-through
  (list (catch :acs-tag (acs-k (make-instance 'acs-b) :y :throw))
        (acs-k (make-instance 'acs-b) :y 3)
        (catch :acs-tag (acs-k (make-instance 'acs-b) :y :throw))
        (acs-k (make-instance 'acs-b) :y 1))
  (:thrown (:b :a 30) :thrown (:b :a 10)))

(deftest acs.threads
  (let ((ths (loop for i below 4
                   collect (let ((i i))
                             (dotcl-thread:make-thread
                              (lambda ()
                                (let ((s 0))
                                  (dotimes (k 300) (incf s (acs-x (make-instance (quote acs-b) :x (+ i k)))))
                                  s)))))))
    (sort (mapcar (function dotcl-thread:thread-join) ths) (function <)))
  (44850 45150 45450 45750))
