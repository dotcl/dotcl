;;; (setf (apply #'f a ... REST) v) with REST a &rest variable is a place: the setf expansion of F
;;; gets the list REST holds. The &rest forwarding that spreads (apply f ... REST) as a call took the
;;; place for a call and left (SETF FUNCALL), which does not exist (modf's AREF inverter).

(defun %sar-set-aref (new-val array &rest idx)
  (let ((copy (copy-seq array)))
    (setf (apply #'aref copy idx) new-val)
    copy))

(defun %sar-set-aref-2d (new-val array &rest idx)
  (setf (apply #'aref array idx) new-val)
  array)

(defun %sar-incf (array &rest idx)
  (incf (apply #'aref array idx) 10)
  array)

(defun %sar-push (array &rest idx)
  (push 5 (apply #'aref array idx))
  array)

(defun %sar-read (array &rest idx) (apply #'aref array idx))

(defun %sar-call (f &rest args) (apply f args))

(deftest setf-apply-rest-place.one-dimensional
  (mapcar (lambda (v) (coerce v 'list))
          (list (%sar-set-aref t (vector 1 2 3) 1)
                (%sar-set-aref 9 (vector 1 2 3) 0)
                (%sar-set-aref 9 (vector 1 2 3) 2)))
  ((1 t 3) (9 2 3) (1 2 9)))

(deftest setf-apply-rest-place.two-dimensional-and-no-copy
  (let ((a (make-array '(2 2) :initial-element 0)))
    (%sar-set-aref-2d 7 a 1 0)
    (list (aref a 0 0) (aref a 0 1) (aref a 1 0) (aref a 1 1)))
  (0 0 7 0))

(deftest setf-apply-rest-place.other-place-forms
  (list (coerce (%sar-incf (vector 1 2 3) 1) 'list)
        (coerce (%sar-push (vector 1 (list 2) 3) 1) 'list))
  ((1 12 3) (1 (5 2) 3)))

(deftest setf-apply-rest-place.apply-of-rest-as-a-call-still-works
  (list (%sar-read (vector 1 2 3) 2)
        (%sar-call #'+ 1 2 3)
        (%sar-call #'list)
        (%sar-call #'max 4 9 2))
  (3 6 nil 9))
