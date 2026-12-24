;;; NEXT-METHOD-P and CALL-NEXT-METHOD read the dispatch state of their own invocation:
;;; after a nested generic call, inside a closure that outlives the method, with
;;; changed arguments, and on another thread.
(require "dotcl-thread")


(defclass nms-a () ())
(defclass nms-b (nms-a) ())
(defclass nms-c (nms-b) ())

(defgeneric nms-p (x))
(defmethod nms-p ((x nms-a)) :a)
(defmethod nms-p ((x nms-b)) (list :b (next-method-p)))
(defmethod nms-p ((x nms-c)) (list :c (next-method-p) (call-next-method)))

(deftest next-method-state.chain
  (list (nms-p (make-instance 'nms-a)) (nms-p (make-instance 'nms-b)) (nms-p (make-instance 'nms-c)))
  (:a (:b t) (:c t (:b t))))

(defgeneric nms-top (x))
(defmethod nms-top ((x nms-a)) :end)
(defmethod nms-top ((x nms-b))
  ;; a nested dispatch of another generic function between entry and the read
  (let ((before (next-method-p)))
    (nms-p (make-instance 'nms-a))
    (nms-p (make-instance 'nms-c))
    (list before (next-method-p) (call-next-method))))

(deftest next-method-state.after-nested-dispatch
  (nms-top (make-instance 'nms-b))
  (t t :end))

(defgeneric nms-esc (x))
(defmethod nms-esc ((x nms-a)) :base)
(defmethod nms-esc ((x nms-b)) (lambda () (list (next-method-p) (call-next-method))))

(deftest next-method-state.escaping-closure
  (let ((f (nms-esc (make-instance 'nms-b))))
    (nms-p (make-instance 'nms-c))
    (list (funcall f) (funcall f)))
  ((t :base) (t :base)))

(defgeneric nms-arg (x y))
(defmethod nms-arg ((x nms-a) y) (list :a y))
(defmethod nms-arg ((x nms-b) y) (call-next-method x (1+ y)))

(deftest next-method-state.changed-arguments
  (nms-arg (make-instance 'nms-b) 1)
  (:a 2))

(defgeneric nms-last (x))
(defmethod nms-last ((x nms-a)) (list (next-method-p)))
(deftest next-method-state.no-next-method
  (nms-last (make-instance 'nms-a))
  (nil))

(deftest next-method-state.threads
  (let* ((n 4)
         (results (make-array n :initial-element nil))
         (threads (loop for i below n
                        collect (let ((i i))
                                  (dotcl-thread:make-thread
                                   (lambda ()
                                     (setf (aref results i)
                                           (loop repeat 2000
                                                 always (equal (nms-p (make-instance 'nms-c)) '(:c t (:b t))))))
                                  )))))
    (dolist (th threads) (dotcl-thread:thread-join th))
    (every #'identity results))
  t)
