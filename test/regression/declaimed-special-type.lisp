;;; A special variable with a proclaimed type (DECLAIM (TYPE ty *var*)): LET / LET* binding
;;; and SETQ / SETF of it check the value (CLHS 3.3.4), as SBCL does at default safety.

(defvar *dst-fix* 0)
(declaim (type fixnum *dst-fix*))
(defvar *dst-any* nil)
(defvar *dst-str* "x")
(declaim (type (or null string) *dst-str*))

(defun %dst-let (v) (let ((*dst-fix* v)) *dst-fix*))
(defun %dst-let* (v) (let* ((a 1) (*dst-fix* v)) (+ a *dst-fix*)))
(defun %dst-setf (v) (let ((*dst-fix* 0)) (setf *dst-fix* v) *dst-fix*))
(defun %dst-setq (v) (let ((*dst-fix* 0)) (setq *dst-fix* v)))
(defun %dst-incf () (let ((*dst-fix* most-positive-fixnum)) (incf *dst-fix*)))
(defun %dst-str (v) (let ((*dst-str* v)) *dst-str*))
(defun %dst-any (v) (let ((*dst-any* v)) *dst-any*))

(defun %dst-outcome (fn &rest args)
  (handler-case (list :ok (apply fn args))
    (type-error () (list :type-error))))

(deftest declaimed-special-type.errors
  (list (%dst-outcome #'%dst-let "a")
        (%dst-outcome #'%dst-let 1.5)
        (%dst-outcome #'%dst-let nil)
        (%dst-outcome #'%dst-let* "a")
        (%dst-outcome #'%dst-setf "a")
        (%dst-outcome #'%dst-setq 1.5)
        (%dst-outcome #'%dst-incf)
        (%dst-outcome #'%dst-str 5))
  ((:type-error) (:type-error) (:type-error) (:type-error) (:type-error) (:type-error)
   (:type-error) (:type-error)))

(deftest declaimed-special-type.valid
  (list (%dst-outcome #'%dst-let 5)
        (%dst-outcome #'%dst-let* 5)
        (%dst-outcome #'%dst-setf -7)
        (%dst-outcome #'%dst-setq most-positive-fixnum)
        (%dst-outcome #'%dst-str "s")
        (%dst-outcome #'%dst-str nil)
        (%dst-outcome #'%dst-any "anything")
        (progn (setf *dst-fix* 9) *dst-fix*))
  ((:ok 5) (:ok 6) (:ok -7) (:ok #.most-positive-fixnum) (:ok "s") (:ok nil) (:ok "anything") 9))

;;; Array, (or null X), hash-table and SATISFIES types: the same checks, and a SATISFIES
;;; predicate runs once per check, failing or not.
(defvar *dst-sv* (vector 1))
(declaim (type simple-vector *dst-sv*))
(defvar *dst-da* (make-array 2 :element-type 'double-float))
(declaim (type (simple-array double-float (*)) *dst-da*))
(defvar *dst-ht* (make-hash-table))
(declaim (type (or null hash-table) *dst-ht*))
(defvar *dst-calls* 0)
(defun %dst-counted-p (x) (incf *dst-calls*) (stringp x))
(deftype %dst-counted () '(satisfies %dst-counted-p))
(defvar *dst-cnt* "s")
(declaim (type %dst-counted *dst-cnt*))

(defun %dst-set-sv (v) (setq *dst-sv* v))
(defun %dst-set-da (v) (setq *dst-da* v))
(defun %dst-let-ht (v) (let ((*dst-ht* v)) *dst-ht*))
(defun %dst-set-cnt (v) (setq *dst-cnt* v))
(defun %dst-let-cnt (v) (let ((*dst-cnt* v)) *dst-cnt*))

(deftest declaimed-special-type.arrays-and-others
  (let ((sv (vector 1 2)) (da (make-array 3 :element-type 'double-float)) (h (make-hash-table)))
    (list (eq (%dst-outcome #'%dst-set-sv sv) nil)
          (%dst-outcome #'%dst-set-sv "abc")
          (%dst-outcome #'%dst-set-sv (make-array 2 :element-type 'double-float))
          (%dst-outcome #'%dst-set-sv (make-array '(2 2)))
          (length (second (%dst-outcome #'%dst-set-da da)))
          (%dst-outcome #'%dst-set-da (vector 1d0))
          (%dst-outcome #'%dst-set-da (make-array 2 :element-type 'single-float))
          (%dst-outcome #'%dst-set-da "ab")
          (second (%dst-outcome #'%dst-let-ht nil))
          (eq h (second (%dst-outcome #'%dst-let-ht h)))
          (%dst-outcome #'%dst-let-ht 5)))
  (nil (:type-error) (:type-error) (:type-error) 3 (:type-error) (:type-error) (:type-error)
   nil t (:type-error)))

(deftest declaimed-special-type.satisfies-once
  (let ((out '()))
    (dolist (f (list #'%dst-set-cnt #'%dst-let-cnt))
      (dolist (v '("x" 5))
        (setq *dst-calls* 0)
        (push (list (car (%dst-outcome f v)) *dst-calls*) out)))
    (nreverse out))
  ((:ok 1) (:type-error 1) (:ok 1) (:type-error 1)))

;;; A CONS-typed special: (LIST) with no argument is NIL, so it is not accepted as a cons; (LIST 1)
;;; and (CONS 1 2) are. A LIST-typed special accepts (LIST).
(defvar *dst-tc* (list 1))
(declaim (type cons *dst-tc*))
(defvar *dst-tl* nil)
(declaim (type list *dst-tl*))
(defun %dst-tc-empty () (setq *dst-tc* (list)))
(defun %dst-tc-let-empty () (let ((*dst-tc* (list))) 1))
(defun %dst-tc-nil () (setq *dst-tc* nil))
(defun %dst-tc-one () (setq *dst-tc* (list 1)))
(defun %dst-tc-cons () (let ((*dst-tc* (cons 1 2))) *dst-tc*))
(defun %dst-tl-empty () (setq *dst-tl* (list)))
(defun %dst-tl-push () (setq *dst-tl* nil) (push 1 *dst-tl*))

(deftest declaimed-special-type.cons-and-list
  (list (%dst-outcome #'%dst-tc-empty) (%dst-outcome #'%dst-tc-let-empty) (%dst-outcome #'%dst-tc-nil)
        (%dst-outcome #'%dst-tc-one) (%dst-outcome #'%dst-tc-cons)
        (%dst-outcome #'%dst-tl-empty) (%dst-outcome #'%dst-tl-push))
  ((:type-error) (:type-error) (:type-error) (:ok (1)) (:ok (1 . 2)) (:ok nil) (:ok (1))))
