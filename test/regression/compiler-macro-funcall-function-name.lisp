;;; A compiler macro applies to (FUNCALL #'NAME ...) and (FUNCALL #'(SETF NAME) ...)
;;; calls (CLHS 3.2.2.1.3), and so to the call a SETF of (NAME ...) expands to when
;;; NAME has no setf expander. A compiler macro of a (SETF NAME) function name
;;; was never consulted before.

(defvar *cmfn-log* nil)

(defun %cmfn-get (a) (list :get a))
(defun (setf %cmfn-get) (v a) (list :set v a))

(define-compiler-macro %cmfn-get (&whole form a)
  (push :get *cmfn-log*)
  (if (eql a 1) '(list :get :rewritten) form))

(define-compiler-macro (setf %cmfn-get) (&whole form v a)
  (push :setf *cmfn-log*)
  (if (eql a 1) `(list :set :rewritten ,v) form))

(defun %cmfn-compile-run (form)
  (setq *cmfn-log* nil)
  (let ((r (funcall (compile nil `(lambda () ,form)))))
    (list r (reverse *cmfn-log*))))

(deftest-emitting-only compiler-macro-funcall-function-name.funcall-sharp-quote-rewritten
  (%cmfn-compile-run '(funcall #'%cmfn-get 1))
  ((:get :rewritten) (:get)))

(deftest-emitting-only compiler-macro-funcall-function-name.funcall-sharp-quote-declined
  (%cmfn-compile-run '(funcall #'%cmfn-get 2))
  ((:get 2) (:get)))

(deftest-emitting-only compiler-macro-funcall-function-name.funcall-setf-name-rewritten
  (%cmfn-compile-run '(funcall #'(setf %cmfn-get) 5 1))
  ((:set :rewritten 5) (:setf)))

(deftest-emitting-only compiler-macro-funcall-function-name.setf-form-declined
  (%cmfn-compile-run '(setf (%cmfn-get 2) 7))
  ((:set 7 2) (:setf)))

(deftest-emitting-only compiler-macro-funcall-function-name.setf-form-rewritten
  (%cmfn-compile-run '(setf (%cmfn-get 1) 9))
  ((:set :rewritten 9) (:setf)))

(deftest-emitting-only compiler-macro-funcall-function-name.local-function-shadows
  (%cmfn-compile-run '(flet ((%cmfn-get (a) (list :local a))) (funcall #'%cmfn-get 1)))
  ((:local 1) nil))
