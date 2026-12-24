;;; SHARED-INITIALIZE / REINITIALIZE-INSTANCE while another thread redefines the class, with the finalization
;;; held open for a while (a COMPUTE-SLOTS method that sleeps): the readers must wait for the redefinition to end,
;;; not give up after a number of retries, and a slot definition taken from the tables before the redefinition
;;; must not end as "no slot named" (the error is signalled to the handlers before anything could run the call
;;; again). Before the wait, 1100-1300 errors a run; under CPU load (30 busy loops) the lookup error was left in
;;; 6 runs of 60. On a failure the result lists the first error types and messages.

(require "dotcl-thread")

(defclass rcsf-meta (standard-class) ())
(defmethod dotcl-mop:validate-superclass ((c rcsf-meta) (s standard-class)) t)
(defmethod dotcl-mop:validate-superclass ((c standard-class) (s rcsf-meta)) t)
(defvar *rcsf-slow* nil)
(defmethod dotcl-mop:compute-slots ((c rcsf-meta))
  (when *rcsf-slow* (sleep 0.01))
  (call-next-method))

(defclass rcsf-base () ((v :initarg :v :initform 0) (w :initarg :w :initform 5)) (:metaclass rcsf-meta))

(deftest-emitting-only redefine-class-shared-initialize-slow-finalize.no-errors
  (let* ((stop nil)
         (msgs '())
         (lock (dotcl-thread:make-lock))
         (workers
           (loop for i below 8
                 collect (let ((i i))
                           (dotcl-thread:make-thread
                            (lambda ()
                              (let ((errors 0) (o (make-instance 'rcsf-base :v i)))
                                (loop until stop
                                      do (handler-case
                                             (progn (shared-initialize o t :v i)
                                                    (reinitialize-instance o :w 3))
                                           (error (e)
                                             (incf errors)
                                             (dotcl-thread:with-lock-held (lock)
                                               (when (< (length msgs) 3)
                                                 (push (list (type-of e) (ignore-errors (princ-to-string e))) msgs))))))
                                errors)))))))
    (setf *rcsf-slow* t)
    (dotimes (k 20)
      (eval `(defclass rcsf-base ()
               ((v :initarg :v :initform 0) (w :initarg :w :initform 5)
                ,@(when (oddp k) '((extra :initform 1))))
               (:metaclass rcsf-meta))))
    (setf *rcsf-slow* nil stop t)
    (let ((n (reduce #'+ (mapcar #'dotcl-thread:thread-join workers))))
      (if (zerop n) 0 (list n msgs))))
  0)
