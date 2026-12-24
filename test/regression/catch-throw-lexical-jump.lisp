;;; A THROW lexically inside its CATCH, with no call between, leaves by branching
;;; to the CATCH's end. These check values, cleanups, nesting, and the cases that
;;; must still take the dynamic path.

(setf dotcl:*save-sil* t)

(defun %ctj-sil (fn) (%flat-text (dotcl:function-sil fn)))
(defun %ctj-has (needle fn) (and (search needle (%ctj-sil fn)) t))

(defvar *ctj-log* nil)
(defvar *ctj-special* :global)

(defun %ctj-target (x)
  (catch 'ctj-target
    (let ((y (* x 2)))
      (progn
        (if (> y 0)
            (unwind-protect (throw 'ctj-target (list y))
              (push :cleanup *ctj-log*))
            :not-thrown)))))

(defun %ctj-called-throw () (throw 'ctj-called :from-call))
(defun %ctj-returns () :ok)

(defun %ctj-after-call ()
  (catch 'ctj-after-call
    (progn (%ctj-returns) (throw 'ctj-after-call :value))))

(defun %ctj-variable (tag)
  (catch tag (throw tag :dynamic)))

(setf dotcl:*save-sil* nil)

(deftest catch-throw-lexical-jump.plain
  (catch 'ctj-plain (throw 'ctj-plain :value))
  :value)

(deftest catch-throw-lexical-jump.nested-forms
  (let ((*ctj-log* nil))
    (list (%ctj-target 3) (reverse *ctj-log*)))
  ((6) (:cleanup)))

(deftest catch-throw-lexical-jump.no-throw
  (%ctj-target 0)
  :not-thrown)

(deftest catch-throw-lexical-jump.nested-same-tag-inner
  (catch 'ctj-same
    (list (catch 'ctj-same (throw 'ctj-same :inner))
          :after))
  (:inner :after))

(deftest catch-throw-lexical-jump.nested-same-tag-deep
  (catch 'ctj-same-deep
    (catch 'ctj-same-deep
      (catch 'ctj-same-deep (throw 'ctj-same-deep :deep))))
  :deep)

(deftest catch-throw-lexical-jump.outer-tag-through-inner
  (catch 'ctj-outer
    (catch 'ctj-inner
      (throw 'ctj-outer :from-inner))
    :not-reached)
  :from-inner)

(deftest catch-throw-lexical-jump.outer-through-inner-cleanup
  (let ((*ctj-log* nil))
    (list (catch 'ctj-outer-up
            (catch 'ctj-inner-up
              (unwind-protect (throw 'ctj-outer-up :value)
                (push :cleanup *ctj-log*))))
          (reverse *ctj-log*)))
  (:value (:cleanup)))

(deftest catch-throw-lexical-jump.cleanup-order
  (let ((*ctj-log* nil))
    (list (catch 'ctj-order
            (unwind-protect
                 (unwind-protect (throw 'ctj-order :value)
                   (push :inner *ctj-log*))
              (push :outer *ctj-log*)))
          (reverse *ctj-log*)))
  (:value (:inner :outer)))

(deftest catch-throw-lexical-jump.special-binding-unwound
  (list (let ((*ctj-special* :bound))
          (catch 'ctj-special
            (let ((*ctj-special* :inner))
              (throw 'ctj-special *ctj-special*))))
        *ctj-special*)
  (:inner :global))

(deftest catch-throw-lexical-jump.multiple-values-zero
  (multiple-value-list (catch 'ctj-mv0 (throw 'ctj-mv0 (values))))
  ())

(deftest catch-throw-lexical-jump.multiple-values-one
  (multiple-value-list (catch 'ctj-mv1 (throw 'ctj-mv1 :one)))
  (:one))

(deftest catch-throw-lexical-jump.multiple-values-three
  (multiple-value-list (catch 'ctj-mv3 (throw 'ctj-mv3 (values 1 2 3))))
  (1 2 3))

(deftest catch-throw-lexical-jump.multiple-values-through-cleanup
  (let ((*ctj-log* nil))
    (list (multiple-value-list
           (catch 'ctj-mvu
             (unwind-protect (throw 'ctj-mvu (values :a :b :c))
               (push :cleanup *ctj-log*))))
          (reverse *ctj-log*)))
  ((:a :b :c) (:cleanup)))

(deftest catch-throw-lexical-jump.variable-tag
  (let ((tag 'ctj-var))
    (list (catch tag (throw tag :dynamic))
          (%ctj-variable 'ctj-var)))
  (:dynamic :dynamic))

(deftest catch-throw-lexical-jump.call-throws-same-tag
  (catch 'ctj-called
    (progn (%ctj-called-throw) (throw 'ctj-called :own)))
  :from-call)

(deftest catch-throw-lexical-jump.call-then-throw
  (%ctj-after-call)
  :value)

(deftest catch-throw-lexical-jump.call-between-then-outer
  (catch 'ctj-outer-call
    (progn (%ctj-returns) (throw 'ctj-outer-call :value)))
  :value)

(deftest catch-throw-lexical-jump.no-catcher
  (handler-case (throw 'ctj-none 1)
    (control-error () :control-error))
  :control-error)

(deftest catch-throw-lexical-jump.cleanup-throws-other-tag
  (let ((*ctj-log* nil))
    (list (catch 'ctj-cleanup-b
            (catch 'ctj-cleanup-a
              (unwind-protect (throw 'ctj-cleanup-a :first)
                (push (catch 'ctj-cleanup-inner
                        (throw 'ctj-cleanup-inner :cleanup-value))
                      *ctj-log*))))
          (reverse *ctj-log*)))
  (:first (:cleanup-value)))

(deftest-compiled-only catch-throw-lexical-jump.target-is-a-branch
  (list (%ctj-has "CatchTagStack.Enter" #'%ctj-target)
        (%ctj-has "Runtime.MakeCatchThrow" #'%ctj-target))
  (t nil))

(deftest-compiled-only catch-throw-lexical-jump.call-between-is-dynamic
  (list (%ctj-has "Runtime.MakeCatchThrow" #'%ctj-after-call)
        (%ctj-has "Runtime.MakeCatchThrow" #'%ctj-variable))
  (t t))

;;; A CATCH of a variable tag between the THROW and an outer constant-tag CATCH
;;; catches the throw when the variable is that tag: the throw must not jump past it.
(defun %ctj-var-between (x)
  (catch 'ctj-a (list (catch x (throw 'ctj-a 1)) :after)))

(deftest catch-throw-lexical-jump.variable-tag-catch-in-between
  (list (%ctj-var-between 'ctj-a) (%ctj-var-between 'ctj-b))
  ((1 :after) 1))
