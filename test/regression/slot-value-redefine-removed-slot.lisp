;;; SLOT-VALUE of a slot that a class redefinition removed, racing with that redefinition, signals what a
;;; missing slot signals (SLOT-MISSING's error) and never UNBOUND-SLOT. The check that the slot exists
;;; and the read of it were two looks at the class; a redefinition between them left a read of a slot that
;;; was no longer there, which found nothing in the vector and reported the slot unbound.

(require "dotcl-thread")

(defvar *svr-unbound* 0)
(defvar *svr-lock* (dotcl-thread:make-lock "svr"))

(defun svr-round ()
  (eval '(defclass svr-c () ((a :initform 1) (b :initform 2))))
  (let* ((insts (loop repeat 8 collect (make-instance 'svr-c)))
         (ths (loop for i in insts
                    collect (let ((i i))
                              (dotcl-thread:make-thread
                               (lambda ()
                                 (handler-case (slot-value i 'b)
                                   (unbound-slot ()
                                     (dotcl-thread:with-lock-held (*svr-lock*) (incf *svr-unbound*)))
                                   (error () nil))))))))
    (eval '(defclass svr-c () ((a :initform 1))))
    (dolist (th ths) (loop while (dotcl-thread:thread-alive-p th) do (sleep 0.001)))))

(deftest slot-value-redefine-removed-slot.never-unbound
  (progn (dotimes (k 400) (svr-round)) *svr-unbound*)
  0)

(deftest slot-value-redefine-removed-slot.after-redefinition-is-missing
  (progn
    (eval '(defclass svr-d () ((a :initform 1) (b :initform 2))))
    (let ((i (make-instance 'svr-d)))
      (eval '(defclass svr-d () ((a :initform 1))))
      (list (slot-exists-p i 'b)
            (handler-case (slot-value i 'b) (unbound-slot () :unbound) (error () :missing))
            (handler-case (slot-boundp i 'b) (unbound-slot () :unbound) (error () :missing)))))
  (nil :missing :missing))
