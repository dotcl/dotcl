;;; (MAKE-ARRAY n) and (MAKE-ARRAY n :INITIAL-ELEMENT x) with nothing else call the runtime entry
;;; directly. The answers, and the errors for a bad dimension, are those of the generic function
;;; (FUNCALL #'MAKE-ARRAY ...), which these tests compare against.

(setf dotcl:*save-sil* t)

(defun %mad-plain (n) (make-array n))
(defun %mad-init (n x) (make-array n :initial-element x))
(defun %mad-generic (&rest args) (apply #'make-array args))

(defun %mad-error (thunk)
  (handler-case (progn (funcall thunk) :no-error)
    (type-error (e) (list :type-error (type-error-datum e)))
    (error (e) (list :error (type-of e)))))

(deftest-emitting-only make-array-direct-entry.sil-calls
  (let ((a (%flat-text (dotcl:function-sil #'%mad-plain)))
        (b (%flat-text (dotcl:function-sil #'%mad-init))))
    (list (and (search "Runtime.MakeArray1" a) t)
          (and (search "Runtime.MakeArrayInit" b) t)
          (and (search "GetFunctionBySymbol" a) t)))
  (t t nil))

(deftest make-array-direct-entry.plain-default
  (let ((v (%mad-plain 3)))
    (list (length v) (type-of v) (array-element-type v) (every #'null v)
          (adjustable-array-p v) (array-has-fill-pointer-p v)))
  (3 (simple-vector 3) t t nil nil))

(deftest make-array-direct-entry.zero
  (list (length (%mad-plain 0)) (length (%mad-init 0 'x)))
  (0 0))

(deftest make-array-direct-entry.init-in-every-element
  (let ((v (%mad-init 4 'x))) (list (coerce v 'list) (type-of v)))
  ((x x x x) (simple-vector 4)))

(deftest make-array-direct-entry.init-object-shared
  (let* ((c (list 1 2)) (v (%mad-init 3 c)))
    (list (eq (aref v 0) c) (eq (aref v 1) c) (eq (aref v 2) c)))
  (t t t))

(deftest make-array-direct-entry.init-nil-and-zero
  (list (coerce (%mad-init 2 nil) 'list) (coerce (%mad-init 2 0) 'list))
  ((nil nil) (0 0)))

(deftest make-array-direct-entry.init-evaluated-once-in-order
  (let ((log '()))
    (let ((v (make-array (progn (push :n log) 2) :initial-element (progn (push :x log) 7))))
      (list (reverse log) (coerce v 'list))))
  ((:n :x) (7 7)))

(deftest make-array-direct-entry.bad-dimension-negative
  (equal (%mad-error (lambda () (%mad-plain -1))) (%mad-error (lambda () (%mad-generic -1))))
  t)

(deftest make-array-direct-entry.bad-dimension-negative-value
  (%mad-error (lambda () (%mad-plain -1)))
  (:type-error -1))

(deftest make-array-direct-entry.bad-dimension-float
  (equal (%mad-error (lambda () (%mad-plain 1.5))) (%mad-error (lambda () (%mad-generic 1.5))))
  t)

(deftest make-array-direct-entry.bad-dimension-symbol
  (equal (%mad-error (lambda () (%mad-plain 'a))) (%mad-error (lambda () (%mad-generic 'a))))
  t)

(deftest make-array-direct-entry.bad-dimension-too-large
  (let ((big (expt 2 62)))
    (list (equal (%mad-error (lambda () (%mad-plain big))) (%mad-error (lambda () (%mad-generic big))))
          (not (eq (%mad-error (lambda () (%mad-plain big))) :no-error))))
  (t t))

(deftest make-array-direct-entry.bad-dimension-with-init
  (list (equal (%mad-error (lambda () (%mad-init -3 0))) (%mad-error (lambda () (%mad-generic -3 :initial-element 0))))
        (equal (%mad-error (lambda () (%mad-init 'a 0))) (%mad-error (lambda () (%mad-generic 'a :initial-element 0)))))
  (t t))

(deftest make-array-direct-entry.dimension-list
  (list (array-dimensions (%mad-plain '(2 3))) (array-dimensions (%mad-init '(2 2) 5))
        (aref (%mad-init '(2 2) 5) 1 1) (array-dimensions (%mad-plain '())))
  ((2 3) (2 2) 5 nil))

(deftest make-array-direct-entry.keyword-forms-keep-their-path
  (let ((a (make-array 3 :adjustable t))
        (b (make-array 3 :fill-pointer 1))
        (c (make-array 3 :initial-element 0 :adjustable t))
        (d (make-array 2 :element-type 'character :initial-element #\z)))
    (list (adjustable-array-p a) (fill-pointer b) (adjustable-array-p c) d))
  (t 1 t "zz"))
