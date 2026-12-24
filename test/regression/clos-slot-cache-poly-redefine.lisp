;;; One call site that reads and writes instances of three classes while one of the three is redefined (slots
;;; reordered, added, removed): the other two classes keep reading their own slots, the redefined one reads the
;;; slot it names under its new layout. Each value is a constant of its class and slot name, so a read through a
;;; stale index shows as a wrong value.

(require "dotcl-thread")

(defvar *cpr-orders* #((x y z) (z x y) (y z x) (x z y) (y x z) (z y x)))

(defun %cpr-form (cls base order extra)
  `(defclass ,cls ()
     (,@(when (eq extra :front) '((w :initform 99)))
      ,@(loop for s in order
              collect `(,s :initarg ,(intern (symbol-name s) :keyword)
                           :initform ,(+ base (ecase s (x 1) (y 2) (z 3)))
                           :accessor ,(intern (format nil "CPR-~A" s))))
      ,@(when (eq extra :back) '((w :initform 99))))))

(eval (%cpr-form 'cpr-a 0 '(x y z) nil))
(eval (%cpr-form 'cpr-b 10 '(x y z) nil))
(eval (%cpr-form 'cpr-c 20 '(z y x) nil))

(defvar *cpr-objs*
  (loop repeat 6 append (list (make-instance 'cpr-a) (make-instance 'cpr-b) (make-instance 'cpr-c))))
(defvar *cpr-stop* nil)

(defun %cpr-base (o) (typecase o (cpr-a 0) (cpr-b 10) (t 20)))

(defun %cpr-check-all (objs)
  (let ((bad 0))
    (dolist (o objs bad)
      (let ((b (%cpr-base o)))
        (unless (and (eql (slot-value o 'x) (+ b 1)) (eql (slot-value o 'y) (+ b 2)) (eql (slot-value o 'z) (+ b 3))
                     (eql (cpr-x o) (+ b 1)) (eql (cpr-y o) (+ b 2)) (eql (cpr-z o) (+ b 3)))
          (incf bad))))))

(defun %cpr-store-all (objs)
  (dolist (o objs)
    (let ((b (%cpr-base o)))
      (setf (slot-value o 'x) (+ b 1) (slot-value o 'y) (+ b 2) (slot-value o 'z) (+ b 3))
      (setf (cpr-x o) (+ b 1) (cpr-y o) (+ b 2) (cpr-z o) (+ b 3)))))

(defun %cpr-reader ()
  (let ((bad 0) (errs 0))
    (loop until *cpr-stop*
          do (handler-case (incf bad (%cpr-check-all *cpr-objs*))
               (error () (incf errs))))
    (list bad errs)))

(defun %cpr-writer ()
  (let ((errs 0))
    (loop until *cpr-stop*
          do (handler-case (%cpr-store-all *cpr-objs*)
               (error () (incf errs))))
    (list 0 errs)))

(deftest-emitting-only clos-slot-cache-poly-redefine.other-classes-keep-their-slots
  (let* ((readers (loop repeat 6 collect (dotcl-thread:make-thread (function %cpr-reader))))
         (writers (loop repeat 2 collect (dotcl-thread:make-thread (function %cpr-writer)))))
    (dotimes (i 1000)
      (eval (%cpr-form 'cpr-b 10 (aref *cpr-orders* (mod i 6)) (if (oddp i) :back nil))))
    (setf *cpr-stop* t)
    (let ((results (mapcar #'dotcl-thread:thread-join (append readers writers))))
      (list (reduce #'+ (mapcar #'first results))
            (reduce #'+ (mapcar #'second results))
            (%cpr-check-all *cpr-objs*))))
  (0 0 0))
