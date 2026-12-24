;;; CLASS-DIRECT-SUBCLASSES keeps its answer until the class table changes.

(defclass dsm-root () ())
(defclass dsm-a (dsm-root) ())
(defclass dsm-b (dsm-root) ())
(defclass dsm-aa (dsm-a) ())

(defun dsm-names (c) (mapcar #'class-name (dotcl-mop:class-direct-subclasses c)))
(defun dsm-scans () (dotcl::%clos-counter 5))
(defun dsm-many (c n) (let ((r nil)) (dotimes (i n r) (setq r (dotcl-mop:class-direct-subclasses c)))))

(deftest-emitting-only clos-direct-subclasses-memo.scans-once
  (let ((root (find-class 'dsm-root)))
    (dsm-many root 3)
    (let ((before (dsm-scans)))
      (dsm-many root 1000)
      (- (dsm-scans) before)))
  0)

(deftest clos-direct-subclasses-memo.values
  (list (dsm-names (find-class 'dsm-root)) (dsm-names (find-class 'dsm-a)) (dsm-names (find-class 'dsm-aa))
        (not (eq (dotcl-mop:class-direct-subclasses (find-class 'dsm-root))
                 (dotcl-mop:class-direct-subclasses (find-class 'dsm-root)))))
  ((dsm-b dsm-a) (dsm-aa) nil t))

(deftest clos-direct-subclasses-memo.follows-class-changes
  (let ((root (find-class 'dsm-root)))
    (dsm-many root 5)
    (defclass dsm-c (dsm-root) ())
    (let ((added (dsm-names root)))
      (defclass dsm-c (dsm-a) ())
      (let ((moved (list (dsm-names root) (dsm-names (find-class 'dsm-a)))))
        (setf (find-class 'dsm-c) nil)
        (list added moved (dsm-names root) (dsm-names (find-class 'dsm-a))))))
  ((dsm-c dsm-b dsm-a) ((dsm-b dsm-a) (dsm-c dsm-aa)) (dsm-b dsm-a) (dsm-aa)))
