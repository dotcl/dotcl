;;; PRINC-TO-STRING / PRIN1-TO-STRING / FORMAT of an instance or structure: the printer finds out once per class
;;; which PRINT-OBJECT methods apply, and asks again when a method or a class changes.

(defclass pom-a () ((x :initform 1)))
(defclass pom-b (pom-a) ())
(defclass pom-c () ())
(defstruct pom-s a)
(defstruct (pom-t (:include pom-s)) b)

(defun pom-misc () (dotcl::%clos-counter 3))
(defun pom-print (o) (princ-to-string o))
(defun pom-many (o n) (let ((r nil)) (dotimes (i n r) (setq r (princ-to-string o)))))

(defmethod print-object ((o pom-a) s) (write-string "A!" s))
(defmethod print-object ((o pom-s) s) (write-string "S!" s))

(deftest-emitting-only print-object-method-memo.found-once-per-class
  (let ((a (make-instance 'pom-a)) (s (make-pom-s)))
    (pom-many a 3) (pom-many s 3)
    (let ((before (pom-misc)))
      (pom-many a 1000) (pom-many s 1000)
      (- (pom-misc) before)))
  0)

(deftest print-object-method-memo.values
  (list (pom-print (make-instance 'pom-a)) (pom-print (make-instance 'pom-b))
        (pom-print (make-pom-s)) (pom-print (make-pom-t))
        (search "POM-C" (pom-print (make-instance 'pom-c)))
        (format nil "~A|~S" (make-instance 'pom-a) (make-pom-s)))
  ("A!" "A!" "S!" "S!" 2 "A!|S!"))

(deftest print-object-method-memo.method-added-and-removed
  (let ((c (make-instance 'pom-c)) (b (make-instance 'pom-b)))
    (pom-many c 5) (pom-many b 5)
    (let ((before (list (pom-print c) (pom-print b))))
      (defmethod print-object ((o pom-c) s) (write-string "C!" s))
      (defmethod print-object ((o pom-b) s) (write-string "B!" s))
      (let ((during (list (pom-print c) (pom-print b))))
        (remove-method #'print-object (find-method #'print-object nil (list (find-class 'pom-c) t)))
        (remove-method #'print-object (find-method #'print-object nil (list (find-class 'pom-b) t)))
        (list (search "POM-C" (first before)) (second before) during (search "POM-C" (pom-print c)) (pom-print b)))))
  (2 "A!" ("C!" "B!") 2 "A!"))

(deftest print-object-method-memo.auxiliary-and-eql-methods
  (let ((c (make-instance 'pom-c)) (c2 (make-instance 'pom-c)))
    (pom-many c 5)
    (defmethod print-object :around ((o pom-c) s) (write-string "<" s) (call-next-method) (write-string ">" s))
    (let ((aux (pom-print c)))
      (remove-method #'print-object (find-method #'print-object '(:around) (list (find-class 'pom-c) t)))
      (eval `(defmethod print-object ((o (eql ',c)) s) (write-string "THE-C" s)))
      (let ((eql (list (pom-print c) (search "POM-C" (pom-print c2)))))
        (remove-method #'print-object (find-method #'print-object nil (list (list 'eql c) t)))
        (list (and (char= (char aux 0) #\<) (char= (char aux (1- (length aux))) #\>)) eql (search "POM-C" (pom-print c))))))
  (t ("THE-C" 2) 2))

(deftest print-object-method-memo.class-redefined
  (let ((o (make-instance 'pom-a)))
    (pom-many o 5)
    (defclass pom-a () ((x :initform 1) (y :initform 2)))
    (list (pom-print o) (pom-print (make-instance 'pom-a))
          (progn (defclass pom-a (pom-c) ()) (pom-print (make-instance 'pom-a)))))
  ("A!" "A!" "A!"))
