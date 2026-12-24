;;; Direct closures keep only the hot fields on the object; the cold metadata
;;; lives in the lazily allocated direct-entry table.

(defun %cds-counter (start) (let ((n start)) (lambda () (incf n))))
(defun %cds-rest (a) (lambda (&rest r) (cons a r)))

(deftest closure-direct-small.values
  (let ((c (%cds-counter 0)) (r (%cds-rest 7)))
    (list (funcall c) (funcall c)
          (funcall r 1 2) (apply r '(3))
          (multiple-value-list (funcall (%cds-rest 9) 4 5))))
  (1 2 (7 1 2) (7 3) ((9 . (4 5)))))

(defvar *cds-sink* nil)
(defun %cds-make (n) (lambda () n))
(defun %cds-run (n) (dotimes (i n) (setq *cds-sink* (%cds-make i))))

(deftest-compiled-only closure-direct-small.allocation
  (list (< (min-allocated-bytes (lambda () (%cds-run 1000)) 5) 150000))
  (t))

;;; The metadata that moved off the object still answers the same.
(defun %cds-f1 (a &optional (b 2) &key c) (list a b c))
(defun %cds-mk (n) (lambda (x &rest r) (declare (ignorable r)) (+ x n)))

(deftest closure-direct-small.metadata
  (let ((cl (%cds-mk 5)))
    (setf (fdefinition '%cds-f2) cl)
    (list (dotcl:function-lambda-list #'%cds-f1)
          (dotcl:function-lambda-list cl)
          (%cds-f1 1) (%cds-f1 1 3 :c 4) (%cds-f2 10) (funcall cl 1 2 3)
          (and (search "%CDS-F1" (format nil "~a" #'%cds-f1)) t)
          (multiple-value-list (funcall (lambda (&rest r) (values-list r)) 1 2 3))
          (mapcar #'funcall (list (%cds-mk 1) (%cds-mk 2)) '(1 2))))
  ((a &optional (b 2) &key c) (x &rest r) (1 2 nil) (1 3 4) 15 6 t (1 2 3) (2 4)))
