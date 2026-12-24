;;; A LET variable bound to a literal lambda and used only as (FUNCALL V ...) is a local function: no closure is
;;; made for the call and no function lookup is done at each call (the shape an inlined alexandria
;;; MAPHASH-KEYS leaves: (let ((function (lambda (k) ...))) ... (funcall function k))). Everything else about the
;;; binding is as before: the values, a lambda that closes over a variable it assigns, a sibling binding of the
;;; same name the lambda must not see, uses of the variable as a value, multiple values, a non-local exit, and
;;; &optional / &rest / &key parameters.

(declaim (inline lfl-map-keys))
(defun lfl-map-keys (function table)
  (maphash (lambda (k v) (declare (ignore v)) (funcall function k)) table))

(defun lfl-keys (table) (let ((keys nil)) (lfl-map-keys (lambda (k) (push k keys)) table) keys))

(defun lfl-basic () (let ((f (lambda (x) (+ x 1)))) (list (funcall f 1) (funcall f 2))))

(defun lfl-assigned ()
  (let ((n 0))
    (let ((bump (lambda (d) (incf n d))))
      (funcall bump 1) (funcall bump 10) (list n (funcall bump 100)))))

(defun lfl-sibling-must-not-be-captured ()
  (let ((x 10))
    (let ((f (lambda () x)) (x 99))
      (list (funcall f) x))))

(defun lfl-used-as-value ()
  (let ((f (lambda (x) (* x 2))))
    (list (funcall f 3) (mapcar f '(1 2 3)))))

(defun lfl-values ()
  (let ((f (lambda (a b) (values a b (+ a b)))))
    (list (multiple-value-list (funcall f 1 2)) (funcall f 3 4))))

(defun lfl-nonlocal ()
  (block out
    (let ((f (lambda (x) (when (> x 2) (return-from out (list :escaped x))) x)))
      (list (funcall f 1) (funcall f 2) (funcall f 3) :unreachable))))

(defun lfl-lambda-list ()
  (let ((f (lambda (a &optional (b 5) &rest r &key (k 7) &allow-other-keys) (list a b r k))))
    (list (funcall f 1) (funcall f 1 2) (funcall f 1 2 :k 3))))

(defun lfl-declared ()
  (let ((f (lambda (x) (* x x))))
    (declare (type function f) (ignorable f))
    (list (funcall f 4))))

(defun lfl-sharp-quote ()
  (let ((f #'(lambda (x) (list :sharp x))) (g (function (lambda () :g))))
    (list (funcall f 1) (funcall g))))

(defun lfl-let* (outer)
  (let* ((f (lambda () outer)) (outer 5))
    (list (funcall f) outer)))

(defun lfl-nested-closure ()
  (let ((f (lambda (x) (+ x 100))))
    (mapcar (lambda (y) (funcall f y)) '(1 2 3))))

(defun lfl-quoted-data-untouched ()
  (let ((f (lambda () 1)))
    (list (funcall f) '(funcall f))))

(deftest let-lambda-funcall-local.values
  (let ((h (make-hash-table)))
    (dotimes (i 5) (setf (gethash i h) (* i i)))
    (list (sort (lfl-keys h) #'<) (lfl-basic) (lfl-assigned) (lfl-sibling-must-not-be-captured)
          (lfl-used-as-value) (lfl-values) (lfl-nonlocal) (lfl-lambda-list) (lfl-declared)
          (lfl-sharp-quote) (lfl-let* 77) (lfl-nested-closure) (lfl-quoted-data-untouched)))
  ((0 1 2 3 4) (2 3) (11 111) (10 99) (6 (2 4 6)) ((1 2 3) 3) (:escaped 3)
   ((1 5 nil 7) (1 2 nil 7) (1 2 (:k 3) 3)) (16) ((:sharp 1) :g) (77 5) (101 102 103) (1 (funcall f))))

(defun lfl-sil-of (name)
  (let ((dotcl:*save-sil* t))
    (eval `(defun ,name (table)
             (let ((keys nil))
               (lfl-map-keys (lambda (k) (push k keys)) table)
               keys)))
    (with-output-to-string (*standard-output*) (disassemble name))))

(deftest let-lambda-funcall-local.sil-has-no-closure-call
  (let ((s (lfl-sil-of 'lfl-sil-probe)))
    ;; An interpreting or emit-free run keeps no SIL to read: nothing to look at there.
    (if (null (search "; disassembly for" s))
        (list t t)
        (list (null (search "CoerceToFunction" s)) (null (search "make-closure" s)))))
  (t t))

;;; A macro in the body can name the variable only in what it expands to. The binding must stay a variable then.
(defmacro lfl-call-f (&rest args) `(funcall f ,@args))      ; calls the variable F by name (anaphoric)
(defmacro lfl-the-f () 'f)                                    ; uses the variable F as a value
(defmacro lfl-twice (form) `(list ,form ,form))               ; repeats a form that mentions the variable
(defmacro lfl-plain (x) `(list :plain ,x))                    ; captures nothing

(defun lfl-anaphoric-call ()
  (let ((f (lambda (x) (* x 2))))
    (list (funcall f 1) (lfl-call-f 21))))

(defun lfl-anaphoric-value ()
  (let ((f (lambda (x) (* x 3))))
    (list (funcall f 1) (mapcar (lfl-the-f) '(1 2)))))

(defun lfl-repeated-form ()
  (let ((f (lambda (x) (+ x 1))))
    (lfl-twice (funcall f 5))))

(defun lfl-plain-macro ()
  (let ((f (lambda (x) (+ x 10))))
    (lfl-plain (funcall f 1))))

(defun lfl-macrolet ()
  (let ((f (lambda (x) (- x))))
    (macrolet ((again (n) `(funcall f ,n)))
      (list (funcall f 1) (again 2)))))

(deftest let-lambda-funcall-local.macros-that-name-the-variable
  (list (lfl-anaphoric-call) (lfl-anaphoric-value) (lfl-repeated-form) (lfl-plain-macro) (lfl-macrolet))
  ((2 42) (3 (3 6)) (6 6) (:plain 11) (-1 -2)))

(defun lfl-sil-of-anaphoric (name)
  (let ((dotcl:*save-sil* t))
    (eval `(defun ,name (n)
             (let ((f (lambda (x) (* x n))))
               (list (funcall f 1) (lfl-call-f 21)))))
    (with-output-to-string (*standard-output*) (disassemble name))))

(deftest let-lambda-funcall-local.anaphoric-macro-keeps-the-closure
  (let ((s (lfl-sil-of-anaphoric 'lfl-sil-anaphoric-probe)))
    ;; An interpreting or emit-free run keeps no SIL to read: nothing to look at there.
    (if (null (search "; disassembly for" s))
        t
        (and (search "make-closure" s) t)))
  t)
