;;; Boundary cases of two-subscript AREF / (SETF AREF) on bit arrays, and of FILL / REPLACE on arrays of
;;; rank other than one (values agree with SBCL 2.6.8).

(defun %bab-r (a i j) (aref a i j))
(defun %bab-w (a i j v) (setf (aref a i j) v))
(defun %bab-kind (thunk) (handler-case (funcall thunk) (type-error () :type-error)))

(deftest bit-array-2d-boundaries.empty-and-single
  (list (let ((a (make-array '(0 5) :element-type 'bit))) (list (array-dimensions a) (array-total-size a)))
        (%bab-kind (lambda () (%bab-r (make-array '(3 0) :element-type 'bit) 0 0)))
        (let ((a (make-array '(1 1) :element-type 'bit :initial-element 1)))
          (list (%bab-r a 0 0) (%bab-w a 0 0 0) (%bab-r a 0 0))))
  (((0 5) 0) :type-error (1 0 0)))

(deftest bit-array-2d-boundaries.word-edges
  (let ((a (make-array '(65 65) :element-type 'bit :initial-element 0)))
    (dolist (p '((0 63) (0 64) (1 0) (63 1) (64 64) (62 2))) (%bab-w a (car p) (cadr p) 1))
    (list (%bab-r a 0 63) (%bab-r a 0 64) (%bab-r a 1 0) (%bab-r a 63 1) (%bab-r a 64 64) (%bab-r a 62 2)
          (%bab-r a 0 62) (%bab-r a 1 1)
          (count 1 (make-array 4225 :element-type 'bit :displaced-to a))))
  (1 1 1 1 1 1 0 0 6))

(deftest bit-array-2d-boundaries.bad-values-and-subscripts
  (let ((a (make-array '(2 2) :element-type 'bit)))
    (list (%bab-kind (lambda () (%bab-w a 0 0 2))) (%bab-kind (lambda () (%bab-w a 0 0 -1)))
          (%bab-kind (lambda () (%bab-w a 0 0 1.0))) (%bab-kind (lambda () (%bab-w a 0 0 nil)))
          (%bab-kind (lambda () (%bab-w a 0 0 t)))
          (list (%bab-w a 1 1 1) (%bab-r a 1 1))
          (%bab-kind (lambda () (%bab-r a 2 0))) (%bab-kind (lambda () (%bab-r a 0 -1)))
          (%bab-kind (lambda () (%bab-r a 0 1.0))) (%bab-kind (lambda () (%bab-r a 0 (expt 2 70))))))
  (:type-error :type-error :type-error :type-error :type-error (1 1)
   :type-error :type-error :type-error :type-error))

(deftest bit-array-2d-boundaries.adjustable-and-initial-contents
  (list (let ((a (make-array '(2 3) :element-type 'bit :adjustable t :initial-element 1)))
          (list (%bab-r a 1 2) (progn (setq a (adjust-array a '(3 4) :initial-element 0)) (%bab-r a 2 3)) (%bab-r a 1 2)))
        (let ((a (make-array '(2 3) :element-type 'bit :initial-contents '((1 0 1) (0 1 0)))))
          (list (%bab-r a 0 0) (%bab-r a 0 1) (%bab-r a 1 1) (%bab-r a 1 2)))
        (aref (make-array '(2 3 2) :element-type 'bit :initial-element 1) 1 2 1))
  ((1 0 1) (1 0 1 0) 1))

(deftest bit-array-2d-boundaries.fill-replace-only-on-sequences
  (list (%bab-kind (lambda () (fill (make-array '(2 2) :initial-element 1) 0)))
        (%bab-kind (lambda () (fill (make-array nil :initial-element 1) 0)))
        (%bab-kind (lambda () (fill (make-array '(2 2) :element-type 'bit) 1)))
        (%bab-kind (lambda () (replace (make-array '(2 2) :initial-element 1) (list 5 6))))
        (%bab-kind (lambda () (replace (list 1 2) (make-array '(2 2) :initial-element 1))))
        (coerce (fill (make-array 3 :initial-element 1) 0) (quote list))
        (coerce (replace (make-array 3 :initial-element 1) (list 7 8)) (quote list))
        (coerce (fill (make-array 4 :element-type (quote bit)) 1) (quote list))
        (%bab-kind (lambda () (let ((v (make-array 6 :initial-element 1))) (fill (make-array '(2 3) :displaced-to v) 0))))
        (let ((v (make-array (quote (2 3)) :initial-element 1))) (coerce (fill (make-array 6 :displaced-to v) 0) (quote list))))
  (:type-error :type-error :type-error :type-error :type-error (0 0 0) (7 8 1) (1 1 1 1) :type-error (0 0 0 0 0 0)))
