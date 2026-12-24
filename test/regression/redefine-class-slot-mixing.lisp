;;; Threads reading and writing the slots of the same instances (slot-value, (setf slot-value), accessors) while
;;; another thread redefines the class so that its slots change position: every read must give the value of the
;;; slot it names, and every write must land in it. An instance brought up to date has its slot vector and layout
;;; rewritten in steps (UpdateObsoleteInstance); an access that took the slot index under the old layout and the
;;; vector under the new one read, or wrote, another slot (thousands of wrong values in a run of 400 redefinitions).
;;; The values are constants per slot name, so a read of another slot, or a store into one, shows as a wrong value.

(require "dotcl-thread")

(defvar *rcm-orders* #((a b c) (c a b) (b c a) (a c b) (b a c) (c b a)))

(defun %rcm-defclass-form (order extra)
  `(defclass rcm-base ()
     (,@(loop for s in order
              collect `(,s :initarg ,(intern (symbol-name s) :keyword)
                           :initform ,(ecase s (a 1) (b 2) (c 3))
                           :accessor ,(intern (format nil "RCM-~A" s))))
      ,@(when extra '((extra :initform 9))))))

(eval (%rcm-defclass-form '(a b c) nil))
(defvar *rcm-objs* (loop repeat 8 collect (make-instance 'rcm-base)))
(defvar *rcm-stop* nil)

(defun %rcm-reader ()
  (let ((bad 0) (errs 0))
    (loop until *rcm-stop*
          do (dolist (o *rcm-objs*)
               (handler-case
                   (progn
                     (unless (and (eql (slot-value o 'a) 1) (eql (slot-value o 'b) 2) (eql (slot-value o 'c) 3)) (incf bad))
                     (unless (and (eql (rcm-a o) 1) (eql (rcm-b o) 2) (eql (rcm-c o) 3)) (incf bad)))
                 (error () (incf errs)))))
    (list bad errs)))

(defun %rcm-writer ()
  (let ((errs 0))
    (loop until *rcm-stop*
          do (dolist (o *rcm-objs*)
               (handler-case
                   (progn (setf (slot-value o 'a) 1) (setf (slot-value o 'b) 2) (setf (slot-value o 'c) 3)
                          (setf (rcm-a o) 1) (setf (rcm-b o) 2) (setf (rcm-c o) 3))
                 (error () (incf errs)))))
    (list 0 errs)))

(deftest-emitting-only redefine-class-slot-mixing.values-stay-in-their-slots
  (let* ((readers (loop repeat 4 collect (dotcl-thread:make-thread (function %rcm-reader))))
         (writers (loop repeat 2 collect (dotcl-thread:make-thread (function %rcm-writer)))))
    (dotimes (i 150)
      (eval (%rcm-defclass-form (aref *rcm-orders* (mod i 6)) (oddp i))))
    (setf *rcm-stop* t)
    (let ((results (mapcar #'dotcl-thread:thread-join (append readers writers))))
      (list (reduce #'+ (mapcar #'first results))
            (reduce #'+ (mapcar #'second results))
            (count-if-not (lambda (o) (and (eql (slot-value o 'a) 1) (eql (slot-value o 'b) 2) (eql (slot-value o 'c) 3)))
                          *rcm-objs*))))
  (0 0 0))
