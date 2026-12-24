;;; (< a b c ...) with three or more arguments in a test position branches on the chain of
;;; comparisons it stands for instead of building the T / NIL value and asking it. The answers,
;;; the order the arguments are evaluated in, and the errors are those of the generic function.

(setf dotcl:*save-sil* t)

(defmacro %nc-ops (op args)
  "Both the compiled test and the generic call of OP on ARGS, as a list of two answers."
  `(list (if (,op ,@args) :yes :no) (if (funcall (function ,op) ,@args) :yes :no)))

(defun %nc-agree (r) (eq (first r) (second r)))

(defun %nc-range (v i) (if (< 127 (aref v i) 192) :in :out))
(defvar *nc-v* (coerce '(0 127 128 191 192 255) '(simple-array (unsigned-byte 8) (*))))

(deftest-emitting-only nary-comparison-branch.test-is-a-branch
  (let ((s (%flat-text (dotcl:function-sil #'%nc-range))))
    (list (and (search "IsNotNil" s) t) (and (search "Runtime.IsTrueLt" s) t)))
  (nil t))

(deftest nary-comparison-branch.range-check
  (loop for i below 6 collect (%nc-range *nc-v* i))
  (:out :out :in :in :out :out))

(deftest nary-comparison-branch.three-four-five-arguments
  (list
   (%nc-agree (%nc-ops < (1 2 3))) (%nc-agree (%nc-ops < (1 3 2))) (%nc-agree (%nc-ops < (1 2 2)))
   (%nc-agree (%nc-ops <= (1 2 2))) (%nc-agree (%nc-ops <= (1 3 2)))
   (%nc-agree (%nc-ops > (3 2 1))) (%nc-agree (%nc-ops > (3 3 1)))
   (%nc-agree (%nc-ops >= (3 3 1))) (%nc-agree (%nc-ops >= (1 3 3)))
   (%nc-agree (%nc-ops = (4 4 4))) (%nc-agree (%nc-ops = (4 4 5)))
   (%nc-agree (%nc-ops < (1 2 3 4))) (%nc-agree (%nc-ops < (1 2 4 3)))
   (%nc-agree (%nc-ops <= (1 1 1 1 1))) (%nc-agree (%nc-ops < (1 2 3 4 5)))
   (%nc-agree (%nc-ops < (5 4 3 2 1))))
  (t t t t t t t t t t t t t t t t))

(deftest nary-comparison-branch.answers
  (list (first (%nc-ops < (1 2 3))) (first (%nc-ops < (1 3 2))) (first (%nc-ops = (4 4 5)))
        (first (%nc-ops >= (3 3 1))) (first (%nc-ops <= (1 3 2))))
  (:yes :no :no :yes :no))

(defvar *nc-log* nil)
(defun %nc-n (x) (push x *nc-log*) x)

(deftest nary-comparison-branch.each-argument-evaluated-once-left-to-right
  (progn (setq *nc-log* nil)
         (list (if (< (%nc-n 1) (%nc-n 2) (%nc-n 3) (%nc-n 4)) :yes :no) (reverse *nc-log*)))
  (:yes (1 2 3 4)))

(deftest nary-comparison-branch.all-arguments-evaluated-after-a-failure
  (progn (setq *nc-log* nil)
         (list (if (< (%nc-n 5) (%nc-n 1) (%nc-n 9)) :yes :no) (reverse *nc-log*)))
  (:no (5 1 9)))

(deftest nary-comparison-branch.side-effecting-middle
  (let ((c 0))
    (list (if (< 0 (incf c) 10) :yes :no) c))
  (:yes 1))

(deftest nary-comparison-branch.value-position-unchanged
  (list (< 1 2 3) (< 1 3 2) (<= 2 2 2) (= 1 1 2))
  (t nil t nil))

(deftest nary-comparison-branch.floats-ratios-complex
  (list (if (< 1 1.5 2) :y :n) (if (< 1/2 2/3 3/4) :y :n) (if (< 1.5d0 1.6 1.7d0) :y :n)
        (if (= 1 1.0 #c(1 0)) :y :n) (if (= 1 1.0 #c(1 1)) :y :n) (if (<= 1/3 1/3 0.5) :y :n)
        (if (> 3 2.5 2.25d0 1/2) :y :n))
  (:y :y :y :y :n :y :y))

(deftest nary-comparison-branch.bad-argument-type
  (flet ((err (thunk) (handler-case (progn (funcall thunk) :no-error)
                        (type-error (e) (list :type-error (type-error-datum e)))
                        (error (e) (list :error (type-of e))))))
    (let ((s "x") (a 1) (b 2) (cx (complex 1 1)) (sym (quote q)))
      (list (equal (err (lambda () (if (< a b s) :y :n))) (err (lambda () (funcall #'< a b s))))
            (equal (err (lambda () (if (< a s b) :y :n))) (err (lambda () (funcall #'< a s b))))
            (equal (err (lambda () (if (< b a s) :y :n))) (err (lambda () (funcall #'< b a s))))
            (equal (err (lambda () (if (= a b sym) :y :n))) (err (lambda () (funcall #'= a b sym))))
            (equal (err (lambda () (if (< a cx b) :y :n))) (err (lambda () (funcall #'< a #c(1 1) b)))))))
  (t t t t t))

(deftest nary-comparison-branch.shadowed-by-a-local-function
  (flet ((< (a b c) (list :local a b c)))
    (if (< 1 2 3) :truthy :falsey))
  :truthy)

(deftest nary-comparison-branch.shadowed-value
  (flet ((< (a b c) (list :local a b c)))
    (< 1 2 3))
  (:local 1 2 3))

(defun %nc-notinline (a b c) (declare (notinline <)) (if (< a b c) :yes :no))
(deftest nary-comparison-branch.notinline
  (list (%nc-notinline 1 2 3) (%nc-notinline 3 2 1))
  (:yes :no))

(defun %nc-fixnums (a b c) (declare (fixnum a b c)) (if (<= a b c) :yes :no))
(deftest nary-comparison-branch.declared-fixnums
  (list (%nc-fixnums 1 2 3) (%nc-fixnums 1 3 2) (%nc-fixnums most-negative-fixnum 0 most-positive-fixnum))
  (:yes :no :yes))

(deftest nary-comparison-branch.nan-and-infinity
  (let* ((inf (handler-case (* 1d308 10d0) (error () nil)))
         (nan (and inf (handler-case (- inf inf) (error () nil)))))
    (if (and inf nan)
        (list (eq (if (< 1d0 nan 3d0) :y :n) (if (funcall #'< 1d0 nan 3d0) :y :n))
              (eq (if (= nan nan nan) :y :n) (if (funcall #'= nan nan nan) :y :n))
              (eq (if (< 0d0 1d0 inf) :y :n) (if (funcall #'< 0d0 1d0 inf) :y :n))
              (eq (if (> inf 1d0 (- inf)) :y :n) (if (funcall #'> inf 1d0 (- inf)) :y :n)))
        (list t t t t)))
  (t t t t))
