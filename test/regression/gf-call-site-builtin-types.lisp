;;; A call site of a generic function that keeps getting an argument of one built-in type (a
;;; string, a double, a hash table, ...) dispatches from the site's cache, and still follows the
;;; methods added later, EQL specializers, CALL-NEXT-METHOD, and an argument of another type.

(defgeneric %gfbt-kind (x))
(defmethod %gfbt-kind ((x t)) :t)
(defmethod %gfbt-kind ((x sequence)) :sequence)

(defun %gfbt-call (x) (%gfbt-kind x))

(deftest gf-call-site-builtin.string-then-others
  (list (%gfbt-call "abc") (%gfbt-call "abd") (%gfbt-call (make-hash-table)) (%gfbt-call "x")
        (%gfbt-call 1.5d0) (%gfbt-call 2.5f0) (%gfbt-call 1/3) (%gfbt-call #\a) (%gfbt-call '(1)) (%gfbt-call "y"))
  (:sequence :sequence :t :sequence :t :t :t :t :sequence :sequence))

(deftest gf-call-site-builtin.method-added-after-the-site-ran
  (progn
    (dotimes (i 50) (%gfbt-call "warm"))
    (defmethod %gfbt-kind ((x string)) (list :string (call-next-method)))
    (list (%gfbt-call "abc") (%gfbt-call (vector 1 2))))
  ((:string :sequence) :sequence))

(defgeneric %gfbt-ht (x))
(defmethod %gfbt-ht ((x hash-table)) :hash-table)
(defmethod %gfbt-ht ((x t)) :other)
(defun %gfbt-ht-call (x) (%gfbt-ht x))

(deftest gf-call-site-builtin.hash-table-site
  (let ((h (make-hash-table :test 'equal)))
    (dotimes (i 30) (%gfbt-ht-call h))
    (list (%gfbt-ht-call h) (%gfbt-ht-call (make-hash-table)) (%gfbt-ht-call "s") (%gfbt-ht-call h)))
  (:hash-table :hash-table :other :hash-table))

(defgeneric %gfbt-num (x))
(defmethod %gfbt-num ((x double-float)) :double)
(defmethod %gfbt-num ((x single-float)) :single)
(defmethod %gfbt-num ((x ratio)) :ratio)
(defmethod %gfbt-num ((x number)) :number)
(defun %gfbt-num-call (x) (%gfbt-num x))

(deftest gf-call-site-builtin.number-site-switching-types
  (progn
    (dotimes (i 30) (%gfbt-num-call 1.5d0))
    (list (%gfbt-num-call 2.5d0) (%gfbt-num-call 1.5f0) (%gfbt-num-call 1/2) (%gfbt-num-call 7)
          (%gfbt-num-call 2.5d0) (%gfbt-num-call (complex 1 2))))
  (:double :single :ratio :number :double :number))

(defgeneric %gfbt-eql (x))
(defmethod %gfbt-eql ((x (eql #\a))) :a)
(defmethod %gfbt-eql ((x character)) :char)
(defun %gfbt-eql-call (x) (%gfbt-eql x))

(deftest gf-call-site-builtin.eql-specializer-on-a-character
  (progn
    (dotimes (i 30) (%gfbt-eql-call #\b))
    (list (%gfbt-eql-call #\b) (%gfbt-eql-call #\a) (%gfbt-eql-call #\b) (%gfbt-eql-call #\a)))
  (:char :a :char :a))

(defgeneric %gfbt-cons (x))
(defmethod %gfbt-cons ((x list)) :list)
(defmethod %gfbt-cons ((x cons)) (list :cons (call-next-method)))
(defun %gfbt-cons-call (x) (%gfbt-cons x))

(deftest gf-call-site-builtin.cons-and-null
  (progn
    (dotimes (i 30) (%gfbt-cons-call '(1)))
    (list (%gfbt-cons-call '(1 2)) (%gfbt-cons-call nil) (%gfbt-cons-call '(3))))
  ((:cons :list) :list (:cons :list)))

(deftest gf-call-site-builtin.method-removed
  (let ((m (defmethod %gfbt-ht ((x string)) :string)))
    (dotimes (i 30) (%gfbt-ht-call "q"))
    (let ((with (%gfbt-ht-call "q")))
      (remove-method #'%gfbt-ht m)
      (list with (%gfbt-ht-call "q"))))
  (:string :other))

;; Strings and vectors that are not a LispString object take the general path, not the type cache.
(defgeneric %gfbt-seq (x))
(defmethod %gfbt-seq ((x t)) :t)
(defmethod %gfbt-seq ((x sequence)) :sequence)
(defmethod %gfbt-seq ((x string)) (list :string (call-next-method)))
(defmethod %gfbt-seq ((x vector)) (list :vector (call-next-method)))
(defun %gfbt-seq-call (x) (%gfbt-seq x))

(deftest gf-call-site-builtin.strings-of-every-shape
  (let ((bs (coerce "abc" 'base-string))
        (adj (make-array 3 :element-type 'character :adjustable t :fill-pointer 3 :initial-element #\a))
        (disp (make-array 2 :element-type 'character :displaced-to (copy-seq "wxyz"))))
    (dotimes (i 50) (%gfbt-seq-call "warm"))
    (list (%gfbt-seq-call "abc") (%gfbt-seq-call bs) (%gfbt-seq-call adj) (%gfbt-seq-call disp)
          (%gfbt-seq-call (vector 1 2)) (%gfbt-seq-call (make-array 2 :element-type 'bit))
          (%gfbt-seq-call '(1)) (%gfbt-seq-call "q")))
  ((:string (:vector :sequence)) (:string (:vector :sequence)) (:string (:vector :sequence))
   (:string (:vector :sequence)) (:vector :sequence) (:vector :sequence) :sequence
   (:string (:vector :sequence))))

(defvar *gfbt-log* nil)
(defgeneric %gfbt-q (x))
(defmethod %gfbt-q ((x t)) (push :t *gfbt-log*) :t)
(defmethod %gfbt-q ((x string)) (push :string *gfbt-log*) (list :s (next-method-p) (call-next-method)))
(defmethod %gfbt-q :before ((x string)) (push :before-s *gfbt-log*))
(defmethod %gfbt-q :after ((x string)) (push :after-s *gfbt-log*))
(defmethod %gfbt-q :around ((x string)) (push :around-in *gfbt-log*) (prog1 (list :around (call-next-method)) (push :around-out *gfbt-log*)))
(defmethod %gfbt-q :before ((x t)) (push :before-t *gfbt-log*))
(defun %gfbt-q-call (x) (%gfbt-q x))

(deftest gf-call-site-builtin.qualifiers-and-next-method
  (progn
    (dotimes (i 40) (%gfbt-q-call "a"))
    (setf *gfbt-log* nil)
    (let ((r (list (%gfbt-q-call "abc") (%gfbt-q-call 5))))
      (list r (reverse *gfbt-log*))))
  (((:around (:s t :t)) :t)
   (:around-in :before-s :before-t :string :t :after-s :around-out :before-t :t)))

(defgeneric %gfbt-n (x))
(defmethod %gfbt-n ((x integer)) :int)
(defmethod no-applicable-method ((g (eql #'%gfbt-n)) &rest args) (list :nam (length args) (if (stringp (first args)) 'string (type-of (first args)))))
(defun %gfbt-n-call (x) (%gfbt-n x))

(deftest gf-call-site-builtin.no-applicable-method-keeps-its-argument
  (progn
    (dotimes (i 40) (%gfbt-n-call "abc"))
    (list (%gfbt-n-call "abc") (%gfbt-n-call 1) (%gfbt-n-call 2.5d0) (%gfbt-n-call "x")))
  ((:nam 1 string) :int (:nam 1 double-float) (:nam 1 string)))

(defgeneric %gfbt-e (x))
(defmethod %gfbt-e ((x t)) :t)
(defmethod %gfbt-e ((x (eql 1.5d0))) :d15)
(defmethod %gfbt-e ((x (eql 1/3))) :third)
(defmethod %gfbt-e ((x (eql 'foo))) :foo)
(defmethod %gfbt-e ((x (eql 7))) :seven)
(defmethod %gfbt-e ((x double-float)) (list :double (call-next-method)))
(defun %gfbt-e-call (x) (%gfbt-e x))

(deftest gf-call-site-builtin.eql-specializers-of-numbers-and-symbols
  (progn
    (dotimes (i 40) (%gfbt-e-call 2.5d0))
    (list (%gfbt-e-call 2.5d0) (%gfbt-e-call 1.5d0) (%gfbt-e-call 1/3) (%gfbt-e-call 1/2)
          (%gfbt-e-call 'foo) (%gfbt-e-call 'bar) (%gfbt-e-call 7) (%gfbt-e-call 8) (%gfbt-e-call 1.5d0)))
  ((:double :t) :d15 :third :t :foo :t :seven :t :d15))

;; Two threads call one site with a mix of types while a third adds and removes a method: every
;; answer is the one the methods in force at the time give (the type of the argument, then
;; whether the extra method existed), and none is wrong in a way no state could explain.
(require "dotcl-thread")
(defgeneric %gfbt-t (x))
(defmethod %gfbt-t ((x t)) :t)
(defmethod %gfbt-t ((x string)) :string)
(defmethod %gfbt-t ((x hash-table)) :table)
(defmethod %gfbt-t ((x double-float)) :double)
(defun %gfbt-t-call (x) (%gfbt-t x))

(deftest gf-call-site-builtin.two-threads-and-a-method-change
  (let* ((stop nil) (bad 0)
         (h (make-hash-table))
         (callers (loop repeat 2
                        collect (dotcl-thread:make-thread
                                 (lambda ()
                                   (let ((n 0))
                                     (loop until stop
                                           do (dolist (p (list (cons "s" '(:string :string-extra))
                                                               (cons h '(:table))
                                                               (cons 1.5d0 '(:double))
                                                               (cons 3 '(:t))))
                                                (unless (member (%gfbt-t-call (car p)) (cdr p)) (incf n))))
                                     n)))))
         (changer (dotcl-thread:make-thread
                   (lambda ()
                     (dotimes (i 200)
                       (let ((m (defmethod %gfbt-t ((x simple-string)) :string-extra)))
                         (dotcl-thread:thread-yield)
                         (remove-method #'%gfbt-t m)))
                     (setf stop t)))))
    (dotcl-thread:thread-join changer)
    (dolist (c callers) (incf bad (dotcl-thread:thread-join c)))
    bad)
  0)
