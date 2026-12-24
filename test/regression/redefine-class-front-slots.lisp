;;; Threads reading and writing the slots of the same instances (slot-value, (setf slot-value), accessors) while
;;; another thread redefines the class so that slots are added to and removed from its front, middle and back and
;;; the others are swapped, or every extra slot comes and goes at once: every index of the slot vector can move
;;; by one or more. Each of the three slots A B C holds the constant of its name, and each extra slot an initform
;;; no read of A B C may show, so a read through an index of the old layout, or a store that went in through
;;; one, shows as a wrong value.

(require "dotcl-thread")

(defvar *rfs-orders* #((a b c) (c a b) (b c a) (a c b) (b a c) (c b a)))
;; The extra slots of a redefinition: none, one in front, two in front, one in the middle, one at the back,
;; the front one gone while another stays, all of them.
(defvar *rfs-extras*
  #((() ()) ((w1) ()) ((w1 w2) ()) (() (w1)) ((w1) (w2)) ((w1) (w2 w3)) ((w1 w2) (w3)) ((w1 w2 w3) ())))

(defun %rfs-defclass-form (order extras)
  (destructuring-bind (front back) extras
    `(defclass rfs-base ()
       (,@(loop for w in front collect `(,w :initform 99))
        ,@(loop for s in order
                collect `(,s :initarg ,(intern (symbol-name s) :keyword)
                             :initform ,(ecase s (a 1) (b 2) (c 3))
                             :accessor ,(intern (format nil "RFS-~A" s))))
        ,@(loop for w in back collect `(,w :initform 98))))))

(eval (%rfs-defclass-form '(a b c) '(() ())))
(defvar *rfs-objs* (loop repeat 8 collect (make-instance 'rfs-base)))
(defvar *rfs-stop* nil)

(defun %rfs-reader ()
  (let ((bad 0) (errs 0))
    (loop until *rfs-stop*
          do (dolist (o *rfs-objs*)
               (handler-case
                   (progn
                     (let ((va (slot-value o 'a)) (vb (slot-value o 'b)) (vc (slot-value o 'c))) (unless (and (eql va 1) (eql vb 2) (eql vc 3)) (incf bad) (format t "BAD-SV ~S ~S ~S~%" va vb vc)))
                     (let ((va (rfs-a o)) (vb (rfs-b o)) (vc (rfs-c o))) (unless (and (eql va 1) (eql vb 2) (eql vc 3)) (incf bad) (format t "BAD-ACC ~S ~S ~S~%" va vb vc))))
                 (error () (incf errs)))))
    (list bad errs)))

(defun %rfs-writer ()
  (let ((errs 0))
    (loop until *rfs-stop*
          do (dolist (o *rfs-objs*)
               (handler-case
                   (progn (setf (slot-value o 'a) 1) (setf (slot-value o 'b) 2) (setf (slot-value o 'c) 3)
                          (setf (rfs-a o) 1) (setf (rfs-b o) 2) (setf (rfs-c o) 3))
                 (error () (incf errs)))))
    (list 0 errs)))

(defun %rfs-run (redefinitions)
  (setf *rfs-stop* nil)
  (let ((readers (loop repeat 6 collect (dotcl-thread:make-thread (function %rfs-reader))))
        (writers (loop repeat 2 collect (dotcl-thread:make-thread (function %rfs-writer)))))
    (dotimes (i redefinitions)
      (eval (%rfs-defclass-form (aref *rfs-orders* (mod (floor i 8) 6)) (aref *rfs-extras* (mod i 8)))))
    (setf *rfs-stop* t)
    (let ((results (mapcar #'dotcl-thread:thread-join (append readers writers))))
      (list (reduce #'+ (mapcar #'first results))
            (reduce #'+ (mapcar #'second results))
            (count-if-not (lambda (o) (and (eql (slot-value o 'a) 1) (eql (slot-value o 'b) 2) (eql (slot-value o 'c) 3)))
                          *rfs-objs*)))))

;; The extra slots change at every redefinition (an index shifts by one or more at each), the order of A B C every 8.
(deftest-emitting-only redefine-class-front-slots.values-stay-in-their-slots
  (%rfs-run 150)
  (0 0 0))
