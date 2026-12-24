;;; EVENP and ODDP of an argument whose type is not known, used as the test of IF, WHEN, UNLESS, COND, AND
;;; or NOT, are answered as a bool by one runtime entry. The answer is the one the function EVENP / ODDP gives,
;;; and a non-integer is the same TYPE-ERROR.

(setf dotcl:*save-sil* t)

(defun %eo-if (x) (if (evenp x) :even :odd))
(defun %eo-when (x) (when (oddp x) :odd))
(defun %eo-unless (x) (unless (oddp x) :even))
(defun %eo-and (x) (and (evenp x) (oddp (1+ x))))
(defun %eo-cond (x) (cond ((evenp x) 1) ((oddp x) 2) (t 3)))
(defun %eo-not (x) (not (evenp x)))
(defun %eo-value (x) (evenp x))
(defun %eo-collect (l) (loop for y in l when (evenp y) collect y))
(defun %eo-filter (l) (remove-if-not #'oddp l))

(defparameter *eo-values*
  (list 0 1 -1 2 -2 3 -3 (expt 2 31) (expt 2 62) (1+ (expt 2 62)) (- (expt 2 62)) most-positive-fixnum
        most-negative-fixnum (1- most-positive-fixnum) (1+ most-negative-fixnum)
        (expt 2 64) (1+ (expt 2 64)) (- (expt 2 64)) (- (1+ (expt 2 64))) (expt 3 100) (- (expt 3 100))))

(deftest evenp-oddp-test-position.same-as-the-function
  (let ((bad '()))
    (dolist (x *eo-values*)
      (let ((e (funcall (function evenp) x)) (o (funcall (function oddp) x)))
        (unless (and (eq (%eo-if x) (if e :even :odd))
                     (eq (%eo-when x) (if o :odd nil))
                     (eq (%eo-unless x) (if o nil :even))
                     (eq (%eo-and x) (and e (funcall (function oddp) (1+ x))))
                     (eql (%eo-cond x) (cond (e 1) (o 2) (t 3)))
                     (eq (%eo-not x) (not e))
                     (eq (%eo-value x) e))
          (push x bad))))
    (list bad (= (length *eo-values*) 21)))
  (nil t))

(defun %eo-error (thunk)
  (handler-case (progn (funcall thunk) :no-error)
    (type-error (e) (list :type-error (type-error-datum e) (type-error-expected-type e)))))

(deftest evenp-oddp-test-position.non-integers
  (list (%eo-error (lambda () (%eo-if 1.5)))
        (%eo-error (lambda () (%eo-when 1/2)))
        (%eo-error (lambda () (%eo-unless "x")))
        (%eo-error (lambda () (%eo-and nil)))
        (%eo-error (lambda () (%eo-cond 2.0d0)))
        (%eo-error (lambda () (%eo-not #\a)))
        (%eo-error (lambda () (%eo-value 'a))))
  ((:type-error 1.5 integer) (:type-error 1/2 integer) (:type-error "x" integer) (:type-error nil integer)
   (:type-error 2.0d0 integer) (:type-error #\a integer) (:type-error a integer)))

(deftest evenp-oddp-test-position.loops
  (list (%eo-collect nil)
        (%eo-collect (list 1))
        (%eo-collect (list 2))
        (%eo-collect (list 2 4 6))
        (%eo-collect (list 1 3 5))
        (%eo-collect (list 1 2 3 4 (expt 2 70) (1+ (expt 2 70))))
        (%eo-filter (list 1 2 3 (expt 2 70) (1+ (expt 2 70))))
        (%eo-error (lambda () (%eo-collect (list 2 4 1.5))))
        (let ((l (list 1 2 3 4))) (list (eq (cdr (%eo-collect l)) nil) l)))
  (nil nil (2) (2 4 6) nil (2 4 1180591620717411303424) (1 3 1180591620717411303425) (:type-error 1.5 integer)
   (nil (1 2 3 4))))

;; The argument is evaluated once, in order, and a multiple-valued argument gives its first value.
(deftest evenp-oddp-test-position.evaluation
  (let ((n 0))
    (list (if (evenp (progn (incf n) 2)) n :no)
          (when (oddp (progn (incf n 10) 3)) n)
          (if (evenp (values 4 5)) :a :b)
          (if (oddp (values 4 5)) :a :b)))
  (1 11 :a :b))

;; A local function of the same name is the one called.
(deftest evenp-oddp-test-position.shadowed
  (list (flet ((oddp (x) (declare (ignore x)) t)) (if (oddp 2) :local :global))
        (labels ((evenp (x) (declare (ignore x)) nil)) (if (evenp 2) :local :global)))
  (:local :global))

(deftest-emitting-only evenp-oddp-test-position.entry
  (let ((a (%flat-text (dotcl:function-sil #'%eo-if)))
        (b (%flat-text (dotcl:function-sil #'%eo-when)))
        (c (%flat-text (dotcl:function-sil #'%eo-value))))
    (list (and (search "Runtime.IsTrueEvenp" a) t) (and (search "Runtime.IsTrueOddp" b) t)
          (and (search "Runtime.IsTrueEvenp" c) t)))
  (t t nil))
