;;; A RETURN-FROM that a macro writes, or one that leaves a function early,
;;; must be seen by everything that reads a block's value or type from the form
;;; at its end.

(defmacro %hbe-bail (name v) `(return-from ,name ,v))

;; A test position that stores T or NIL on its arms.
(declaim (inline %hbe-pred))
(defun %hbe-pred (x) (progn (when (< x 0) (%hbe-bail %hbe-pred 5)) (eql x 1)))
(defun %hbe-test-inline (x) (let ((v nil)) (if (setq v (%hbe-pred x)) (list :then v) (list :else v))))
(defun %hbe-test-block (x)
  (let ((v nil))
    (if (setq v (block nil (progn (when (< x 0) (return 5)) (eql x 1)))) (list :then v) (list :else v))))
(deftest hidden-block-exit.test-value
  (list (%hbe-test-inline -5) (%hbe-test-inline 1) (%hbe-test-block -5) (%hbe-test-block 2))
  ((:then 5) (:then t) (:then 5) (:else nil)))

;; The result type of a function: several values must not come through a
;; variable, and a value of another type is not an error.
(defun %hbe-fix (x) (when (zerop x) (return-from %hbe-fix (values x :extra))) 7)
(defun %hbe-dbl (x) (when (zerop x) (%hbe-bail %hbe-dbl (values x :extra))) 2.5d0)
(defun %hbe-one-fix (x) (let ((v (%hbe-fix x))) v))
(defun %hbe-one-dbl (x) (let ((v (%hbe-dbl x))) v))
(deftest hidden-block-exit.return-values
  (list (multiple-value-list (%hbe-one-fix 0)) (multiple-value-list (%hbe-one-dbl 0)))
  ((0) (0)))

(defun %hbe-symbol (x) (when (< x 0) (return-from %hbe-symbol :neg)) 7)
(deftest hidden-block-exit.return-type
  (let ((r (%hbe-symbol -1))) (if (eql r 7) (+ r 1) r))
  :neg)

(defun %hbe-local (x)
  (flet ((f (y) (when (zerop y) (%hbe-bail f (values y :extra))) 7))
    (let ((v (f x))) v)))
(deftest hidden-block-exit.local-function
  (multiple-value-list (%hbe-local 0))
  (0))

(declaim (type (simple-array (unsigned-byte 8) (*)) *hbe-bytes*))
(defparameter *hbe-bytes* (make-array 2 :element-type '(unsigned-byte 8) :initial-element 3))
(defun %hbe-array (x) (when (< x 0) (%hbe-bail %hbe-array (vector :k :l))) *hbe-bytes*)
(deftest hidden-block-exit.array-type
  (list (let ((v (%hbe-array -1))) (aref v 0)) (let ((v (%hbe-array 1))) (aref v 0)))
  (:k 3))

;; An inline body split into the variables of MULTIPLE-VALUE-BIND.
(declaim (inline %hbe-two))
(defun %hbe-two (x) (values (if (< x 0) (%hbe-bail %hbe-two (values :x :y)) x) 2))
(deftest hidden-block-exit.mv-bind
  (multiple-value-bind (a b) (%hbe-two -1) (list a b))
  (:x :y))
