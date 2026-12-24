;;; A DEFUN whose parameters are all declared FIXNUM, whose value is a fixnum, and that reads no parameter in a native integer
;;; position (an identity, a constant) is the native method. Its boxed entry links a frame of its own, as a typed function's
;;; does: the call is no slower than the same function without the declaration, and the frame is where a backtrace taken from
;;; a called function looks for it.

(defvar *ndf-bt* nil)
(defun %ndf-probe () (setf *ndf-bt* (mapcar (lambda (f) (princ-to-string f)) (dotcl:backtrace))) 0)

(defun %ndf-id (x) (declare (fixnum x)) x)
(defun %ndf-const (x) (declare (fixnum x) (ignore x)) 7)
(defun %ndf-first (x y) (declare (fixnum x y) (ignore y)) x)
(defun %ndf-self (n) (declare (fixnum n)) (if (< n 1) 0 (%ndf-self (1- n))))
(defun %ndf-tail (n a) (declare (fixnum n a)) (if (< n 1) a (%ndf-tail (1- n) a)))
(defun %ndf-nested (x) (declare (fixnum x)) (%ndf-probe) x)

(deftest %ndf-values
  (list (%ndf-id 5) (%ndf-id -5) (%ndf-id 4611686018427387903) (%ndf-const 3) (%ndf-first 8 9)
        (funcall #'%ndf-id 41) (apply #'%ndf-first '(1 2)) (mapcar #'%ndf-id '(1 2 3))
        (%ndf-self 100) (%ndf-tail 1000000 6) (funcall (symbol-function '%ndf-const) 0))
  (5 -5 4611686018427387903 7 8 41 1 (1 2 3) 0 6 7))

(deftest %ndf-argument-checks
  (list (handler-case (funcall #'%ndf-id "a") (type-error () :type-error))
        (handler-case (funcall #'%ndf-id 2.5) (type-error () :type-error))
        (handler-case (apply #'%ndf-id '(:k)) (type-error () :type-error))
        (handler-case (funcall #'%ndf-id (expt 2 70)) (type-error () :type-error))
        (handler-case (funcall #'%ndf-id) (error () :arity-error))
        (handler-case (funcall #'%ndf-first 1) (error () :arity-error)))
  (:type-error :type-error :type-error :type-error :arity-error :arity-error))

(deftest %ndf-redefinition
  (list (funcall #'%ndf-id 1)
        (progn (defun %ndf-id (x) (declare (fixnum x)) (declare (ignorable x)) 99) (funcall #'%ndf-id 1))
        (progn (defun %ndf-id (x) x) (funcall #'%ndf-id :any)))
  (1 99 :any))

(deftest %ndf-frame-in-backtrace
  (progn (setf *ndf-bt* nil) (funcall #'%ndf-nested 3)
         (and (some (lambda (s) (search "%NDF-NESTED" (string-upcase s))) *ndf-bt*) t))
  t)

;; The boxed entry of such a function is self-framed, as the entry of a function without the declaration is.
(defun %ndf-id2 (x) (declare (fixnum x)) x)
(deftest-emitting-only %ndf-self-framed
  (flet ((framed (f) (dotnet:static "DotCL.LispFunction" "SelfFramedP" f)))
    (list (framed #'%ndf-id2) (framed #'%ndf-const) (framed #'%ndf-first)))
  (t t t))
