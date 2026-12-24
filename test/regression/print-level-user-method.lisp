;;; *PRINT-LEVEL* does not count an object printed by a program's own PRINT-OBJECT method as a level:
;;; what the method prints starts from the level the object itself is at. Every expected value is
;;; what SBCL gives as well.

(defclass plm-node () ((val :initarg :val :accessor plm-val :initform nil)))
(defmethod print-object ((n plm-node) s) (format s "<PN ~S>" (plm-val n)))

(defclass plm-kid () ((tag :initarg :tag :accessor plm-tag :initform nil)))
(defmethod print-object ((k plm-kid) s)
  (print-unreadable-object (k s :type t) (format s "~S" (plm-tag k))))

(defstruct (plm-stpo (:print-object (lambda (o s) (format s "#<PLMS ~S>" (plm-stpo-a o))))) a)

(deftest print-level-user-method.instance-level-1
  (let ((*print-level* 1)) (prin1-to-string (make-instance 'plm-node :val (list 1 (list 2)))))
  "<PN (1 #)>")

(deftest print-level-user-method.instance-level-2
  (let ((*print-level* 2)) (prin1-to-string (make-instance 'plm-node :val (list 1 (list 2)))))
  "<PN (1 (2))>")

(deftest print-level-user-method.unreadable-level-1
  (let ((*print-level* 1)) (prin1-to-string (make-instance 'plm-kid :tag (list 1 (list 2)))))
  "#<PLM-KID (1 #)>")

(deftest print-level-user-method.unreadable-level-2
  (let ((*print-level* 2)) (prin1-to-string (make-instance 'plm-kid :tag (list 1 (list 2)))))
  "#<PLM-KID (1 (2))>")

(deftest print-level-user-method.level-0
  (let ((*print-level* 0)) (prin1-to-string (make-instance 'plm-node :val (list 1 (list 2)))))
  "<PN #>")

(deftest print-level-user-method.struct-print-object-level-1
  (let ((*print-level* 1)) (prin1-to-string (make-plm-stpo :a (list 1 (list 2)))))
  "#<PLMS (1 #)>")

(deftest print-level-user-method.struct-print-object-in-list
  (let ((*print-level* 2)) (prin1-to-string (list (make-plm-stpo :a (list 1 (list 2))))))
  "(#<PLMS (1 #)>)")

(deftest print-level-user-method.in-a-list-level-2
  (let ((*print-level* 2)) (prin1-to-string (list (make-instance 'plm-node :val (list 1 (list 2))))))
  "(<PN (1 #)>)")

(deftest print-level-user-method.in-a-list-level-3
  (let ((*print-level* 3)) (prin1-to-string (list (make-instance 'plm-node :val (list 1 (list 2))))))
  "(<PN (1 (2))>)")

(deftest print-level-user-method.nested-instances
  (let ((*print-level* 1))
    (prin1-to-string (make-instance 'plm-node :val (make-instance 'plm-node :val (list 1)))))
  "<PN <PN (1)>>")

(deftest print-level-user-method.pretty
  (let ((*print-level* 1) (*print-pretty* t))
    (prin1-to-string (make-instance 'plm-node :val (list 1 (list 2)))))
  "<PN (1 #)>")

(deftest print-level-user-method.format-a
  (let ((*print-level* 1)) (format nil "~A" (make-instance 'plm-node :val (list 1 (list 2)))))
  "<PN (1 #)>")

(deftest print-level-user-method.logical-block
  (let ((*print-level* 1))
    (with-output-to-string (s)
      (pprint-logical-block (s nil) (write (make-instance 'plm-node :val (list 1 (list 2))) :stream s))))
  "<PN #>")
