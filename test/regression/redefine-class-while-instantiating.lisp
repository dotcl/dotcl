;;; Threads calling MAKE-INSTANCE, the accessors and SLOT-VALUE of a class while another thread
;;; redefines it (slots added and removed): none of them may fail. A plan or an inline cache built
;;; for the old layout used to be applied to a slot vector sized for the new one (an index error).

(require "dotcl-thread")

(defclass rcwi-base () ((v :initarg :v :initform 0 :accessor rcwi-v)
                        (w :initarg :w :initform 5 :reader rcwi-w)))
(defclass rcwi-kid (rcwi-base) ((k :initarg :k :initform 1 :accessor rcwi-k)))
(defvar *rcwi-keep* (loop for i below 50 collect (make-instance 'rcwi-kid :v i)))

(deftest-emitting-only redefine-class-while-instantiating.no-errors
  (let* ((stop nil)
         (workers
           (loop for i below 12
                 collect (let ((i i))
                           (dotcl-thread:make-thread
                            (lambda ()
                              (let ((errors 0) (n 0) (messages nil))
                                (loop until stop
                                      do (handler-case
                                             (let ((o (make-instance (if (evenp i) 'rcwi-base 'rcwi-kid)
                                                                     :v i :w 2)))
                                               (setf (rcwi-v o) (1+ (rcwi-v o)))
                                               (setf (slot-value o 'w) 9)
                                               (slot-value o 'w)
                                               (incf n)
                                               (let ((p (nth (mod n 50) *rcwi-keep*)))
                                                 (rcwi-v p) (rcwi-k p) (setf (rcwi-k p) n)))
                                           (error (c) (incf errors)
                                          (when (< (length messages) 3)
                                            (push (format nil "~S: ~A" (type-of c) (ignore-errors (princ-to-string c)))
                                                  messages)))))
                                (cons errors messages)))))))
         (redefs 0))
    (dotimes (k 150)
      (eval `(defclass rcwi-base ()
               ((v :initarg :v :initform 0 :accessor rcwi-v)
                (w :initarg :w :initform 5 :reader rcwi-w)
                ,@(when (oddp k) '((extra :initform 1))))))
      (when (zerop (mod k 3))
        (eval `(defclass rcwi-kid (rcwi-base)
                 ((k :initarg :k :initform 1 :accessor rcwi-k)
                  ,@(when (oddp k) '((z :initarg :z)))))))
      (incf redefs))
    (setf stop t)
    ;; A failure shows what the errors were (their type and text), not only how many.
    (let* ((results (mapcar #'dotcl-thread:thread-join workers))
           (total (reduce #'+ (mapcar #'car results))))
      (if (zerop total)
          (list redefs 0)
          (list redefs total (loop for r in results append (cdr r))))))
  (150 0))
