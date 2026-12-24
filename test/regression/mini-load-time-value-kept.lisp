;;; The tree-walk evaluator evaluates a LOAD-TIME-VALUE form once, however many other forms it
;;; evaluates in between, also when the form comes out of a macro expansion. Its other memos are tables
;;; of fixed size, so enough other forms are evaluated here to push any entry of those out.
;;; %MINI-EVAL is called directly so the test means the same compiled, interpreted and emit-free.

(defun mltv-eval (form) (dotcl.cil-compiler::%mini-eval form nil))

(defvar *mltv-runs* 0)

;; A new form at each expansion, so that only the expansion being kept can give the same value again.
(defmacro mltv-cell () (list 'load-time-value '(list (incf *mltv-runs*))))

(defmacro mltv-wrap (form) `(progn ,form))

;;; Distinct lambda forms (each made twice: the evaluator remembers a form it meets a second time) and
;;; distinct macro forms; 20000 of each is over the size of the fixed tables.
(defun mltv-crowd ()
  (dotimes (i 20000)
    (let ((f (list 'function (list 'lambda (list 'x) (list '+ 'x i)))))
      (dotimes (k 2) (mltv-eval f)))
    (mltv-eval (list 'mltv-wrap i))))

(deftest mini-load-time-value-kept.the-form-itself
  (let* ((*mltv-runs* 0)
         (form (list 'load-time-value (list 'list (list 'incf '*mltv-runs*))))
         (first (mltv-eval form)))
    (mltv-crowd)
    (list (eq first (mltv-eval form)) *mltv-runs*))
  (t 1))

(deftest mini-load-time-value-kept.many-forms
  (let* ((*mltv-runs* 0)
         (forms (loop repeat 20000
                      collect (list 'load-time-value (list 'incf '*mltv-runs*)))))
    (mapc #'mltv-eval forms)
    (mapc #'mltv-eval forms)
    *mltv-runs*)
  20000)

(deftest mini-load-time-value-kept.inside-a-macro-expansion
  (let* ((*mltv-runs* 0)
         (form (list 'mltv-cell))
         (first (mltv-eval form)))
    (mltv-crowd)
    (let ((runs *mltv-runs*))
      (list (eq first (mltv-eval form)) (- *mltv-runs* runs))))
  (t 0))


;;; A macro form inside the expansion of another: the inner one was written by the program and passed
;;; through, so it is the same form each time and keeps its own expansion.
(deftest mini-load-time-value-kept.inside-a-nested-expansion
  (let* ((*mltv-runs* 0)
         (form (list 'mltv-wrap (list 'mltv-cell)))
         (first (mltv-eval form)))
    (mltv-crowd)
    (list (eq first (mltv-eval form)) *mltv-runs*))
  (t 1))

;;; An expansion that shares its parts or is circular is still looked through in one pass, and quoted
;;; data in it is not looked into.
(defmacro mltv-shared ()
  (let ((tree (list 'quote 1)))
    (dotimes (i 40) (setf tree (list 'list tree tree)))
    `(if nil ,tree :shared)))

(defmacro mltv-circular ()
  (let ((data (list 'load-time-value 1)))
    (setf (cddr data) data)
    `(if nil ',data :circular)))

(deftest mini-load-time-value-kept.shared-and-circular-expansions
  (list (mltv-eval (list 'mltv-shared)) (mltv-eval (list 'mltv-circular)))
  (:shared :circular))
