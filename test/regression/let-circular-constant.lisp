;;; A circular constant, or one that shares its parts many times over, in the places the compiler's
;;; rewrites walk: the init or the body of a binding, a lambda, the argument of a FUNCALL or of a
;;; local function, the body of MULTIPLE-VALUE-BIND, LOOP, a comparison with a FIXNUM variable. A walk
;;; that looks inside quoted data did not return.

(declaim (fixnum lcc-global))
(defvar lcc-global 7)
(defvar lcc-cell (list nil))
(defun lcc-two () (values 1 2))

(defun lcc-circular-cdr () (let ((c (list 5 2))) (setf (cddr c) c) c))
(defun lcc-circular-car () (let ((c (list nil))) (setf (car c) c) c))
;; The CAR is a number: an error that names one of the shared conses as its datum would print it whole.
(defun lcc-shared () (let ((c (list 1))) (dotimes (i 40) (setf c (cons c c))) (cons 5 c)))

;;; K stands for the quoted constant.
(defvar *lcc-templates*
  '((init . (let ((x K)) (consp x)))
    (body . (let ((x 1)) (list x K)))
    (two-inits . (let ((x K) (y K)) (list (consp x) (consp y))))
    (lambda-body . (let ((f (lambda () K))) (list (funcall f))))
    (funcall-arg . (let ((f (lambda (a) (consp a)))) (funcall f K)))
    (lambda-quote-beside . (let ((f (lambda () 1))) (list (funcall f) K)))
    (lambda-over-var . (let ((v 2) (f (lambda (a) a))) (list v (funcall f K))))
    (mvb-body . (multiple-value-bind (a b) (lcc-two) (list a b K)))
    (mvb-local . (flet ((two () (values 1 2))) (declare (inline two)) (multiple-value-bind (a b) (two) (list a b K))))
    (mvb-flet-arg . (flet ((two (z) (values z 2))) (declare (inline two)) (multiple-value-bind (a b) (two K) (list (consp a) b))))
    (loop-with . (loop with x = K repeat 1 collect (consp x)))
    (loop-for . (loop for i from 0 below 2 for x = K collect (consp x)))
    (loop-bound . (let ((n 2)) (loop with y = K for i from 0 below n collect i)))
    (make-array . (let ((d 2)) (let ((y K) (a (make-array d))) (list (consp y) (length a)))))
    (let-star-array . (let* ((y K) (a (make-array 3))) (declare (type simple-vector a)) (list (consp y) (length a))))
    (inline-return . (block b (flet ((f (z) (list z))) (declare (inline f)) (f (if (consp K) (return-from b :r) 1)))))
    (compare . (let ((i 0)) (declare (fixnum i)) (< i (if (consp K) 1 2))))
    (shiftf . (let ((a 1) (b 2)) (list (shiftf a b (consp K)) a b)))
    (setq-test . (symbol-macrolet ((s (car lcc-cell))) (if (setq s (consp K)) 1 2)))
    (global . (list lcc-global (consp K)))
    (macrolet . (macrolet ((m (v) v)) (let ((x K)) (m (consp x)))))
    (substituted . (let ((x K)) (let ((y x)) (consp y))))
    (reduce-body . (reduce (lambda (a b) (list a b K)) (list 1 2 3)))
    (reduce-constant . (reduce (lambda (a b) (list a b)) (list 1 2) :initial-value K))
    (reduce-macro . (block r (reduce (lambda (a b) (macrolet ((m () (quote a))) (list (m) b K))) (list 1 2))))
    (inline-literal . (symbol-macrolet ((s (car lcc-cell))) (flet ((f (z) (setq s 1) (list z K))) (declare (inline f)) (f 2))))
    (fixnum-compare . (let ((n 5)) (declare (type fixnum n)) (if (= n (car K)) :y :n)))
    (fixnum-parameter . (funcall (lambda (n) (declare (type fixnum n)) (if (< n (car K)) :y :n)) 5))
    (fixnum-arithmetic . (funcall (lambda (n) (declare (type fixnum n)) (list (+ n (length (list K))) (= n (if (consp K) 5 6)))) 5))))

;;; The form of TEMPLATE with CONSTANT quoted where K stands.
(defun lcc-form (template constant)
  (subst (list 'quote constant) 'k (cdr template)))

;;; Run FUNCTION; T when it comes back, with a value or with an error of the form's own (a comparison
;;; with a list is one).
(defun lcc-returns (function)
  (handler-case (progn (funcall function) t)
    (type-error () t)))

(defun lcc-compile-failures (constant)
  (loop for template in *lcc-templates*
        unless (lcc-returns (compile nil (list 'lambda '() (lcc-form template constant))))
          collect (car template)))

(defun lcc-file-failures (constant)
  (let ((source (format nil "~a/lcc-probe.lisp" (regression-temp-dir)))
        (fasl (format nil "~a/lcc-probe.fasl" (regression-temp-dir)))
        (names (loop for template in *lcc-templates*
                     collect (intern (format nil "LCC-PROBE-~a" (car template))))))
    (with-open-file (o source :direction :output :if-exists :supersede)
      (let ((*print-circle* t) (*print-pretty* nil) (*package* *package*))
        (format o "(in-package ~s)~%" (package-name *package*))
        (loop for template in *lcc-templates*
              for name in names
              do (format o "(defun ~s () ~s)~%" name (lcc-form template constant)))))
    (load (compile-file source :output-file fasl))
    (loop for name in names
          unless (lcc-returns name)
            collect name)))

(deftest-emitting-only let-circular-constant.compile-circular-cdr
  (lcc-compile-failures (lcc-circular-cdr))
  nil)

(deftest-emitting-only let-circular-constant.compile-circular-car
  (lcc-compile-failures (lcc-circular-car))
  nil)

(deftest-emitting-only let-circular-constant.compile-shared
  (lcc-compile-failures (lcc-shared))
  nil)

(deftest-compiled-only let-circular-constant.file-circular-cdr
  (lcc-file-failures (lcc-circular-cdr))
  nil)

(deftest-compiled-only let-circular-constant.file-circular-car
  (lcc-file-failures (lcc-circular-car))
  nil)

(deftest-compiled-only let-circular-constant.file-shared
  (lcc-file-failures (lcc-shared))
  nil)

(deftest-emitting-only let-circular-constant.values
  (let ((c (lcc-circular-cdr)))
    (list (eq (funcall (compile nil (list 'lambda '() (list 'let (list (list 'x (list 'quote c))) 'x)))) c)
          (funcall (compile nil (list 'lambda '(n)
                                      '(declare (type fixnum n))
                                      (list 'if (list '= 'n (list 'car (list 'quote c))) :y :n)))
                   5)))
  (t :y))
