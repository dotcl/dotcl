;;; A closure made in an initializer of a lambda list and an assignment of the parameter in the body (or the
;;; other way round) share the parameter.

(deftest default-form-closure-assignment.flet-immediate-lambda
  (let ((k nil))
    (flet ((f (&key d (m (push (lambda () d) k))) (declare (ignorable m)) ((lambda (c) (setq d c)) 7)))
      (f))
    (funcall (car k)))
  7)

(deftest default-form-closure-assignment.flet-optional
  (let ((k nil))
    (flet ((f (d &optional (m (push (lambda () d) k))) (declare (ignorable m)) (setq d 7) d))
      (list (f 1) (funcall (car k)))))
  (7 7))

(deftest default-form-closure-assignment.labels
  (let ((k nil))
    (labels ((f (d &optional (m (push (lambda () d) k))) (declare (ignorable m)) ((lambda (c) (setq d c)) 7) d))
      (list (f 1) (funcall (car k)))))
  (7 7))

(deftest default-form-closure-assignment.lambda
  (let ((k nil))
    (funcall (lambda (&key d (m (push (lambda () d) k))) (declare (ignorable m)) (let ((c 7)) (setq d c))))
    (funcall (car k)))
  7)

(deftest default-form-closure-assignment.kept-lambda
  (let* ((k nil) (f (lambda (&key d (m (push (lambda () d) k))) (declare (ignorable m)) (setq d 7))))
    (mapcar f '(:d) '(1))
    (funcall (car k)))
  7)

(defvar *%dfca* nil)
(defun %dfca-defun (&key d (m (push (lambda () d) *%dfca*))) (declare (ignorable m)) (setq d 7))
(deftest default-form-closure-assignment.defun
  (progn (setq *%dfca* nil) (%dfca-defun) (funcall (car *%dfca*)))
  7)

(deftest default-form-closure-assignment.assigned-by-a-lambda-in-the-initializer
  (let ((k nil))
    (flet ((f (c &optional (m (reduce (lambda (x y) (setq c (+ x y)) c) '(3 4)))) (push (lambda () (list c m)) k)))
      (f 1))
    (funcall (car k)))
  (7 7))

(deftest default-form-closure-assignment.assigned-by-a-local-function-called-once
  (list (flet ((f (b &optional (m (flet ((g (&optional a) (setq b 7) a)) (g 1)))) (list b m))) (f 300)))
  ((7 1)))

(deftest default-form-closure-assignment.two-initializers
  (let ((k nil))
    (flet ((f (c &optional (m (push (lambda () c) k)) (n (incf c))) (declare (ignorable m)) (list c n)))
      (list (f 3) (funcall (car k)))))
  ((4 4) 4))

(deftest default-form-closure-assignment.closure-assigns-and-body-reads
  (flet ((f (c &optional (s (lambda (v) (setq c v)))) (funcall s 7) c)) (f 1))
  7)

(deftest default-form-closure-assignment.restart-clause
  (let ((k nil))
    (restart-case (invoke-restart 'r 1)
      (r (c &optional (m (push (lambda () c) k))) (declare (ignorable m)) (setq c 7)))
    (funcall (car k)))
  7)

(deftest default-form-closure-assignment.supplied-p
  (let ((k nil))
    (flet ((f (&optional (c 1 cp) (m (push (lambda () (list c cp)) k))) (declare (ignorable m)) (setq cp 7)))
      (f))
    (funcall (car k)))
  (1 7))

(deftest default-form-closure-assignment.outer-variable
  (let ((z 0) (k nil))
    (flet ((f (&optional (a (progn (push (lambda () z) k) 1))) (setq z a))) (f 5) (f))
    (list z (funcall (car k))))
  (1 1))
