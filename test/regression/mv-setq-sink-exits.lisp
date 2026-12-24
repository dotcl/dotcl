;;; SETQ and MULTIPLE-VALUE-SETQ of a call substituted inline move the
;;; assignment to the VALUES at the end of the body. Every way of leaving the
;;; body before its end must still assign.

(defmacro %mvse-hidden (v) `(return-from %mvse-b ,v))
(defmacro %mvse-named (name v) `(return-from ,name ,v))
(define-symbol-macro %mvse-symbol (return-from %mvse-d (values 100 200)))
(defvar *mvse-cleanups* 0)

(declaim (inline %mvse-a %mvse-b %mvse-c %mvse-d %mvse-e %mvse-f %mvse-g %mvse-h
                 %mvse-i %mvse-j %mvse-k %mvse-l %mvse-m
                 %mvse-n %mvse-o))
(defun %mvse-a (x) (block nil (when (< x 0) (return (values 100 200))) (values x 2)))
(defun %mvse-b (x) (when (< x 0) (%mvse-hidden (values 100 200))) (values x 2))
(defun %mvse-c (x) (when (< x 0) (%mvse-named %mvse-c (values 100 200))) (values x 2))
(defun %mvse-d (x) (when (< x 0) %mvse-symbol) (values x 2))
(defun %mvse-e (x) (macrolet ((out () '(return-from %mvse-e (values 100 200))))
                     (when (< x 0) (out))
                     (values x 2)))
(defun %mvse-f (x) (dolist (i (list x)) (when (< i 0) (return-from %mvse-f (values 100 200)))) (values x 2))
(defun %mvse-g (x) (block nil (loop for i in (list x) do (when (< i 0) (return-from %mvse-g (values 100 200))))
                       (values x 2)))
(defun %mvse-h (x) (prog () (when (< x 0) (return (values 100 200))) (return (values x 2))))
(defun %mvse-i (x) (block nil (unwind-protect (when (< x 0) (return (values 100 200))) (incf *mvse-cleanups*)) (values x 2)))
(defun %mvse-j (x) (block nil (when (< x 0) (return 100)) (values x)))
(defun %mvse-k (x) (multiple-value-bind (p q) (%mvse-a x) (values p q)))
(defun %mvse-l (x) (block nil (when (< x 0) (throw 'mvse (values 100 200))) (values x 2)))
(defun %mvse-m (x) (let ((n 0)) (tagbody again (incf n) (when (< n 3) (go again))) (values x n)))
(defun %mvse-n (x) (when (< x -100) (return-from %mvse-n (values 0 0))) (%mvse-a x))
(defun %mvse-o (x)
  (block nil
    (do ((i 0 (1+ i))) ((> i 3)) (when (= i 1) (return)))
    (block nil (when (< x 0) (return-from %mvse-o (values 100 200))))
    (values x 2)))

(defmacro %def-mvse (name f &optional (fixnums (quote (a b))))
  `(defun ,name (x)
     (list (let ((a 0) (b 0)) (multiple-value-setq (a b) (,f x)) (list a b))
           (let ((a 0) (b 0)) (list (multiple-value-setq (a b) (,f x)) a b))
           (let ((a 0) (b 0)) (setf (values a b) (,f x)) (list a b))
           (let ((a 0)) (declare (fixnum a)) (setq a (,f x)) a)
           (let ((a 0)) (declare (type (unsigned-byte 64) a)) (setq a (,f x)) a)
           (let ((a 0) (b 0)) (declare (fixnum ,@fixnums)) (multiple-value-setq (a b) (,f x)) (list a b)))))

(%def-mvse %mvse-call-a %mvse-a)
(%def-mvse %mvse-call-b %mvse-b)
(%def-mvse %mvse-call-c %mvse-c)
(%def-mvse %mvse-call-d %mvse-d)
(%def-mvse %mvse-call-e %mvse-e)
(%def-mvse %mvse-call-f %mvse-f)
(%def-mvse %mvse-call-g %mvse-g)
(%def-mvse %mvse-call-h %mvse-h)
(%def-mvse %mvse-call-i %mvse-i)
;; %MVSE-J returns one value, so B becomes NIL.
(%def-mvse %mvse-call-j %mvse-j (a))
(%def-mvse %mvse-call-k %mvse-k)
(%def-mvse %mvse-call-l %mvse-l)
(%def-mvse %mvse-call-m %mvse-m)
(%def-mvse %mvse-call-n %mvse-n)
(%def-mvse %mvse-call-o %mvse-o)

(defun %mvse-expected (a b) (list (list a b) (list a a b) (list a b) a a (list a b)))

(deftest mv-setq-sink-exits.early
  (mapcar (lambda (f) (equal (funcall f -5) (%mvse-expected 100 200)))
          (list #'%mvse-call-a #'%mvse-call-b #'%mvse-call-c #'%mvse-call-d #'%mvse-call-e
                #'%mvse-call-f #'%mvse-call-g #'%mvse-call-h #'%mvse-call-i #'%mvse-call-k
                #'%mvse-call-n #'%mvse-call-o))
  (t t t t t t t t t t t t))

(deftest mv-setq-sink-exits.end
  (mapcar (lambda (f) (equal (funcall f 7) (%mvse-expected 7 2)))
          (list #'%mvse-call-a #'%mvse-call-b #'%mvse-call-c #'%mvse-call-d #'%mvse-call-e
                #'%mvse-call-f #'%mvse-call-g #'%mvse-call-h #'%mvse-call-i #'%mvse-call-k
                #'%mvse-call-l #'%mvse-call-n #'%mvse-call-o))
  (t t t t t t t t t t t t t))

(deftest mv-setq-sink-exits.one-value
  (list (%mvse-call-j -5) (%mvse-call-j 7))
  (((100 nil) (100 100 nil) (100 nil) 100 100 (100 nil))
   ((7 nil) (7 7 nil) (7 nil) 7 7 (7 nil))))

(deftest mv-setq-sink-exits.tagbody
  (equal (%mvse-call-m 7) (%mvse-expected 7 3))
  t)

(deftest mv-setq-sink-exits.cleanup
  (let ((before *mvse-cleanups*))
    (%mvse-call-i -5)
    (- *mvse-cleanups* before))
  6)

(deftest mv-setq-sink-exits.throw
  (let ((a 1) (b 2))
    (list (catch 'mvse (multiple-value-setq (a b) (%mvse-l -5)) :no) a b))
  (100 1 2))
