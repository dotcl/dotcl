;;; The meaning of dynamic bindings of special variables: what another thread sees, how a
;;; non-local exit restores a value, PROGV, MAKUNBOUND and SETF of SYMBOL-VALUE inside a binding,
;;; and WITH-STANDARD-IO-SYNTAX.

(require "dotcl-thread")

(defvar *sbs-a* :global-a)
(defvar *sbs-b* :global-b)
(defvar *sbs-c* :global-c)

(defun %sbs-in-thread (fn)
  (dotcl-thread:thread-join (dotcl-thread:make-thread fn :name "sbs")))

(deftest special-binding.other-thread-does-not-see-binding
  (let ((*sbs-a* :bound-in-main))
    (list *sbs-a*
          (%sbs-in-thread (lambda () *sbs-a*))))
  (:bound-in-main :global-a))

(deftest special-binding.binding-in-thread-invisible-to-main
  (let ((in-thread (%sbs-in-thread (lambda () (let ((*sbs-a* :thread)) *sbs-a*)))))
    (list in-thread *sbs-a*))
  (:thread :global-a))

(deftest special-binding.threads-bind-independently
  (let ((ths (loop for i from 1 to 6
                   collect (let ((i i))
                             (dotcl-thread:make-thread
                              (lambda ()
                                (let ((*sbs-a* i))
                                  (loop repeat 2000 do (assert (eql *sbs-a* i)))
                                  *sbs-a*)))))))
    (list (mapcar #'dotcl-thread:thread-join ths) *sbs-a*))
  ((1 2 3 4 5 6) :global-a))

(deftest special-binding.new-thread-sees-global-setq
  (let ((old *sbs-b*))
    (unwind-protect
         (progn (setq *sbs-b* :changed-global)
                (%sbs-in-thread (lambda () *sbs-b*)))
      (setq *sbs-b* old)))
  :changed-global)

(deftest special-binding.thread-setq-inside-own-binding-stays-local
  (list (%sbs-in-thread (lambda () (let ((*sbs-c* 1)) (setq *sbs-c* 2) *sbs-c*)))
        *sbs-c*)
  (2 :global-c))

(deftest special-binding.explicit-initial-binding-in-thread
  (let ((v (let ((*sbs-a* :main)) *sbs-a*)))
    (list v (%sbs-in-thread (let ((captured :captured))
                              (lambda () (let ((*sbs-a* captured)) *sbs-a*))))))
  (:main :captured))

(deftest special-binding.throw-restores
  (list (catch 'tag (let ((*sbs-a* :inner)) (throw 'tag *sbs-a*)))
        *sbs-a*)
  (:inner :global-a))

(deftest special-binding.return-from-restores
  (list (block b (let ((*sbs-a* :inner) (*sbs-b* :inner-b)) (return-from b (list *sbs-a* *sbs-b*))))
        *sbs-a* *sbs-b*)
  ((:inner :inner-b) :global-a :global-b))

(deftest special-binding.handler-case-restores
  (list (handler-case (let ((*sbs-a* :inner)) (error "x"))
          (error () *sbs-a*))
        *sbs-a*)
  (:global-a :global-a))

(deftest special-binding.unwind-protect-cleanup-sees-outer
  (let ((seen nil))
    (catch 'out
      (let ((*sbs-a* :inner))
        (unwind-protect (throw 'out nil)
          (setq seen *sbs-a*))))
    (list seen *sbs-a*))
  (:inner :global-a))

(deftest special-binding.nested-same-variable
  (list (let ((*sbs-a* 1))
          (list *sbs-a*
                (let ((*sbs-a* 2))
                  (list *sbs-a* (let ((*sbs-a* 3)) *sbs-a*) *sbs-a*))
                *sbs-a*))
        *sbs-a*)
  ((1 (2 3 2) 1) :global-a))

(deftest special-binding.binding-sees-outer-value-in-init
  (let ((*sbs-a* 10))
    (let ((*sbs-a* (list *sbs-a*)) (*sbs-b* *sbs-a*))
      (list *sbs-a* *sbs-b*)))
  ((10) 10))

(deftest special-binding.let-star-sequential
  (let ((*sbs-a* 1))
    (let* ((*sbs-a* (1+ *sbs-a*)) (*sbs-b* (* 10 *sbs-a*)))
      (list *sbs-a* *sbs-b*)))
  (2 20))

(deftest special-binding.progv-binds-and-restores
  (list (progv '(*sbs-a* *sbs-b*) '(1 2) (list *sbs-a* *sbs-b*))
        *sbs-a* *sbs-b*)
  ((1 2) :global-a :global-b))

(deftest special-binding.progv-fewer-values-leaves-unbound
  (list (progv '(*sbs-a* *sbs-b*) '(1)
          (list *sbs-a* (boundp '*sbs-b*)))
        (boundp '*sbs-b*) *sbs-b*)
  ((1 nil) t :global-b))

(deftest special-binding.progv-restores-on-throw
  (list (catch 'x (progv '(*sbs-a*) '(:p) (throw 'x *sbs-a*)))
        *sbs-a*)
  (:p :global-a))

(deftest special-binding.makunbound-inside-binding-is-local
  (list (let ((*sbs-a* 1)) (makunbound '*sbs-a*) (boundp '*sbs-a*))
        (boundp '*sbs-a*) *sbs-a*)
  (nil t :global-a))

(deftest special-binding.makunbound-then-set-inside-binding
  (list (let ((*sbs-a* 1)) (makunbound '*sbs-a*) (setf (symbol-value '*sbs-a*) 5) *sbs-a*)
        *sbs-a*)
  (5 :global-a))

(deftest special-binding.symbol-value-setf-inside-binding-hits-binding
  (list (let ((*sbs-a* 1)) (setf (symbol-value '*sbs-a*) 2) *sbs-a*)
        *sbs-a*)
  (2 :global-a))

(deftest special-binding.symbol-value-setf-outside-binding-is-global
  (let ((old *sbs-c*))
    (unwind-protect
         (progn (setf (symbol-value '*sbs-c*) :new-global)
                (list (let ((*sbs-c* :local)) (symbol-value '*sbs-c*)) *sbs-c*))
      (setf (symbol-value '*sbs-c*) old)))
  (:local :new-global))

(deftest special-binding.global-value-set-while-bound-is-hidden
  ;; A thread started inside a binding sets the global value; the binding of the
  ;; creating thread is unaffected and the global change is visible afterwards.
  (let ((old *sbs-c*))
    (unwind-protect
         (let ((*sbs-c* :main-local))
           (%sbs-in-thread (lambda () (setf (symbol-value '*sbs-c*) :set-by-thread)))
           (list *sbs-c* (progn (makunbound '*sbs-c*) (boundp '*sbs-c*))))
      (setf (symbol-value '*sbs-c*) old)))
  (:main-local nil))

(deftest special-binding.global-value-after-thread-set
  (let ((old *sbs-c*))
    (unwind-protect
         (progn
           (let ((*sbs-c* :main-local))
             (%sbs-in-thread (lambda () (setf (symbol-value '*sbs-c*) :set-by-thread))))
           *sbs-c*)
      (setf (symbol-value '*sbs-c*) old)))
  :set-by-thread)

(deftest special-binding.defvar-of-new-variable-inside-binding
  (let ((*sbs-a* :bound))
    (eval '(defvar *sbs-late* :late-global))
    (list *sbs-a* (symbol-value '*sbs-late*)
          (let ((*sbs-late* :late-bound)) *sbs-late*)
          *sbs-late*))
  (:bound :late-global :late-bound :late-global))

(deftest special-binding.special-declared-local-binding
  (flet ((peek () (symbol-value '*sbs-b*)))
    (list (let ((*sbs-b* :x)) (declare (special *sbs-b*)) (peek))
          (peek)))
  (:x :global-b))

(deftest special-binding.read-in-closure-sees-current-binding
  (let ((f (lambda () *sbs-a*)))
    (list (funcall f) (let ((*sbs-a* :in)) (funcall f)) (funcall f)))
  (:global-a :in :global-a))

(deftest special-binding.with-standard-io-syntax
  (let ((*print-base* 8) (*read-default-float-format* 'double-float))
    (list (with-standard-io-syntax (list *print-base* *read-default-float-format* *package*))
          *print-base*
          *read-default-float-format*))
  ((10 single-float #.(find-package "COMMON-LISP-USER")) 8 double-float))

(deftest special-binding.with-standard-io-syntax-restores-on-throw
  (let ((*print-base* 3))
    (list (catch 'x (with-standard-io-syntax (throw 'x *print-base*)))
          *print-base*))
  (10 3))

(deftest special-binding.package-binding
  (let ((p (make-package "SBS-PKG" :use nil)))
    (unwind-protect
         (list (let ((*package* p)) (package-name *package*))
               (package-name *package*))
      (delete-package p)))
  ("SBS-PKG" "COMMON-LISP-USER"))

(deftest special-binding.deep-recursion-binding
  (labels ((f (n) (if (zerop n) *sbs-a* (let ((*sbs-a* n)) (+ 0 (f (1- n)) 0)))))
    (list (f 2000) *sbs-a*))
  (1 :global-a))

(deftest special-binding.many-variables-at-once
  (let ((*sbs-a* 1) (*sbs-b* 2) (*sbs-c* 3) (*print-base* 4) (*print-radix* nil)
        (*read-base* 5) (*print-case* :upcase) (*print-circle* nil))
    (list *sbs-a* *sbs-b* *sbs-c* *print-base* *read-base*))
  (1 2 3 4 5))

(deftest special-binding.thread-stress
  (let* ((ths (loop for k from 1 to 4
                    collect (let ((k k))
                              (dotcl-thread:make-thread
                               (lambda ()
                                 (let ((ok t))
                                   (loop repeat 3000
                                         do (let ((*sbs-a* k) (*sbs-b* (* 10 k)))
                                              (unless (and (eql *sbs-a* k) (eql *sbs-b* (* 10 k))) (setq ok nil))
                                              (catch 'e (let ((*sbs-a* (- k))) (throw 'e nil)))
                                              (unless (eql *sbs-a* k) (setq ok nil))))
                                   ok))))))
         (results (mapcar #'dotcl-thread:thread-join ths)))
    (list results *sbs-a* *sbs-b*))
  ((t t t t) :global-a :global-b))
