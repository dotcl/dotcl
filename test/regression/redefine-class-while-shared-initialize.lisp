;;; SHARED-INITIALIZE (and so REINITIALIZE-INSTANCE) of instances while another thread redefines
;;; their class must not fail: the slot tables it reads are rewritten in steps by the redefinition,
;;; and a torn read used to end as an index error.

(require "dotcl-thread")

(defclass rcsi-base () ((v :initarg :v :initform 0) (w :initarg :w :initform 5)))

(deftest-emitting-only redefine-class-while-shared-initialize.no-errors
  (let* ((stop nil)
         (workers
           (loop for i below 8
                 collect (let ((i i))
                           (dotcl-thread:make-thread
                            (lambda ()
                              (let ((errors 0) (o (make-instance 'rcsi-base :v i)))
                                (loop until stop
                                      do (handler-case
                                             (progn (shared-initialize o t :v i)
                                                    (reinitialize-instance o :w 3))
                                           (error () (incf errors))))
                                errors))))))
         (redefs 0))
    (dotimes (k 150)
      (eval `(defclass rcsi-base ()
               ((v :initarg :v :initform 0) (w :initarg :w :initform 5)
                ,@(when (oddp k) '((extra :initform 1))))))
      (incf redefs))
    (setf stop t)
    (list redefs (reduce #'+ (mapcar #'dotcl-thread:thread-join workers))))
  (150 0))
