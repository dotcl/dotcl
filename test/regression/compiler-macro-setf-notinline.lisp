;;; NOTINLINE, proclaimed or declared, disables the compiler macro of a
;;; (SETF NAME) function name as it does that of a symbol (CLHS 3.2.2.1.1), and
;;; a declaration at the head of a LET body counts as much as one in LOCALLY.

(defun (setf %cmsn-global) (v o) (setf (car o) v) v)
(define-compiler-macro (setf %cmsn-global) (v o) (declare (ignore v o)) :expanded)
(declaim (notinline (setf %cmsn-global)))

(defun (setf %cmsn-local) (v o) (setf (car o) v) v)
(define-compiler-macro (setf %cmsn-local) (v o) (declare (ignore v o)) :expanded)

(defun %cmsn-named (x) x)
(define-compiler-macro %cmsn-named (x) (declare (ignore x)) :expanded)

(defun %cmsn-proclaimed-setf ()
  (let ((o (list 0))) (list (setf (%cmsn-global o) 5) o)))

(defun %cmsn-proclaimed-funcall ()
  (let ((o (list 0))) (list (funcall #'(setf %cmsn-global) 6 o) o)))

;; An INLINE declaration does not undo the proclamation for the compiler macro,
;; as for a symbol.
(defun %cmsn-proclaimed-inline ()
  (let ((o (list 0)))
    (declare (inline (setf %cmsn-global)))
    (list (setf (%cmsn-global o) 7) o)))

(defun %cmsn-declared-defun (o)
  (declare (notinline (setf %cmsn-local)))
  (list (setf (%cmsn-local o) 5) (funcall #'(setf %cmsn-local) 6 o) o))

(defun %cmsn-declared-let ()
  (let ((o (list 0)))
    (declare (notinline (setf %cmsn-local)))
    (list (setf (%cmsn-local o) 5) o)))

(defun %cmsn-declared-let* ()
  (let* ((o (list 0)))
    (declare (notinline (setf %cmsn-local)))
    (list (setf (%cmsn-local o) 5) o)))

(defun %cmsn-declared-mvb ()
  (multiple-value-bind (o) (list 0)
    (declare (notinline (setf %cmsn-local)))
    (list (setf (%cmsn-local o) 5) o)))

(defun %cmsn-declared-locally ()
  (let ((o (list 0)))
    (locally (declare (notinline (setf %cmsn-local)))
      (list (funcall #'(setf %cmsn-local) 6 o) o))))

(defun %cmsn-declared-outer ()
  (let ((o (list 0)))
    (declare (notinline (setf %cmsn-local)))
    (flet ((store () (setf (%cmsn-local o) 8)))
      (list (store) o))))

(defun %cmsn-named-let ()
  (let ((x 1))
    (declare (notinline %cmsn-named))
    (%cmsn-named x)))

(defun %cmsn-local-function ()
  (flet (((setf %cmsn-local) (v o) (list v o)))
    (list (setf (%cmsn-local 1) 2)
          (funcall #'(setf %cmsn-local) 3 4))))

(defun %cmsn-applies ()
  (let ((o (list 0)))
    (list (setf (%cmsn-local o) 5) (funcall #'(setf %cmsn-local) 6 o) o)))

(deftest compiler-macro-setf-notinline.proclaimed-setf-form
  (%cmsn-proclaimed-setf)
  (5 (5)))

(deftest compiler-macro-setf-notinline.proclaimed-funcall
  (%cmsn-proclaimed-funcall)
  (6 (6)))

(deftest compiler-macro-setf-notinline.proclaimed-declared-inline
  (%cmsn-proclaimed-inline)
  (7 (7)))

(deftest compiler-macro-setf-notinline.declared-defun
  (%cmsn-declared-defun (list 0))
  (5 6 (6)))

(deftest compiler-macro-setf-notinline.declared-let
  (list (%cmsn-declared-let) (%cmsn-declared-let*) (%cmsn-declared-mvb))
  ((5 (5)) (5 (5)) (5 (5))))

(deftest compiler-macro-setf-notinline.declared-locally
  (%cmsn-declared-locally)
  (6 (6)))

(deftest compiler-macro-setf-notinline.declared-outer
  (%cmsn-declared-outer)
  (8 (8)))

(deftest compiler-macro-setf-notinline.declared-let-symbol-name
  (%cmsn-named-let)
  1)

(deftest compiler-macro-setf-notinline.local-function-shadows
  (%cmsn-local-function)
  ((2 1) (3 4)))

(deftest-emitting-only compiler-macro-setf-notinline.applies-without-notinline
  (%cmsn-applies)
  (:expanded :expanded (0)))
