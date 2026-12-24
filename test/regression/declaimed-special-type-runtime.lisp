;;; A special variable with a proclaimed type (DECLAIM (TYPE ty *var*)): the run-time ways of giving it a value
;;; (SET, (SETF SYMBOL-VALUE), PROGV, the initial value of DEFVAR / DEFPARAMETER) check the value; a variable with
;;; no proclaimed type is not affected.

(defvar *dstr-fix* 0)
(declaim (type fixnum *dstr-fix*))
(defvar *dstr-plain* 0)

(defun %dstr-outcome (thunk)
  (handler-case (list :ok (funcall thunk))
    (type-error () (list :type-error))))

(deftest declaimed-special-type-runtime.set
  (list (%dstr-outcome (lambda () (set '*dstr-fix* "a")))
        (%dstr-outcome (lambda () (setf (symbol-value '*dstr-fix*) 1.5)))
        (%dstr-outcome (lambda () (set '*dstr-fix* 3)))
        (%dstr-outcome (lambda () (setf (symbol-value '*dstr-fix*) -4)))
        (%dstr-outcome (lambda () (set '*dstr-plain* "a")))
        (%dstr-outcome (lambda () (setf (symbol-value '*dstr-plain*) :k))))
  ((:type-error) (:type-error) (:ok 3) (:ok -4) (:ok "a") (:ok :k)))

(deftest declaimed-special-type-runtime.progv
  (list (%dstr-outcome (lambda () (progv '(*dstr-fix*) '("a") *dstr-fix*)))
        (%dstr-outcome (lambda () (progv '(*dstr-fix*) '(5) *dstr-fix*)))
        (%dstr-outcome (lambda () (progv '(*dstr-plain* *dstr-fix*) '("x" 9) (list *dstr-plain* *dstr-fix*))))
        (%dstr-outcome (lambda () (progv '(*dstr-plain* *dstr-fix*) '("x" "y") 1)))
        (%dstr-outcome (lambda () (progv '(*dstr-fix*) '() (boundp '*dstr-fix*))))
        ;; a refused PROGV binds nothing
        (progn (setq *dstr-fix* 11)
               (%dstr-outcome (lambda () (progv '(*dstr-plain* *dstr-fix*) '("q" "bad") 1)))
               (list *dstr-fix* (not (equal *dstr-plain* "q")))))
  ((:type-error) (:ok 5) (:ok ("x" 9)) (:type-error) (:ok nil) (11 t)))

(deftest declaimed-special-type-runtime.defvar
  (progn
    (proclaim '(type fixnum *dstr-new1* *dstr-new2* *dstr-new3*))
    (list (%dstr-outcome (lambda () (eval '(defvar *dstr-new1* "a"))))
          (%dstr-outcome (lambda () (eval '(defparameter *dstr-new2* 1.5))))
          (%dstr-outcome (lambda () (eval '(defvar *dstr-new3* 7))))
          (%dstr-outcome (lambda () (eval '(defvar *dstr-new4* "free"))))))
  ((:type-error) (:type-error) (:ok *dstr-new3*) (:ok *dstr-new4*)))

