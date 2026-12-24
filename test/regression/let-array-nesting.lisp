;;; A LET* or LET that binds an array made with a literal :ELEMENT-TYPE and a variable after it is compiled as nested
;;; LETs, so that the later variable (the accumulator) is analysed with the array in scope. The answers are those of
;;; SBCL for the same forms: same-name rebinding, specials, declarations, order of the inits, closures, SETQ,
;;; single and empty bindings, multiple values.

(defvar *lan-sp* :global)
(defun lan-read-sp () *lan-sp*)
(defvar *lan-log* nil)
(defun lan-note (x) (push x *lan-log*) x)

(defun lan-lets-same-name ()
  (let* ((a (make-array 3 :element-type 'fixnum :initial-element 1)) (a (+ (length a) 10)) (s 0))
    (incf s a) (list a s)))
(defun lan-lets-special ()
  (let* ((v (make-array 3 :element-type 'double-float :initial-element 1d0)) (*lan-sp* (aref v 0)) (s 0d0))
    (incf s (aref v 1)) (list s (lan-read-sp))))
(defun lan-let-special-parallel ()
  (let ((v (make-array 3 :element-type 'fixnum :initial-element 2)) (*lan-sp* 7) (s 0))
    (dotimes (i 3) (incf s (aref v i))) (list s (lan-read-sp))))
(defun lan-let-special-init-reads ()
  (let ((*lan-sp* :outer))
    (let ((v (make-array 2 :element-type 'fixnum :initial-element 1)) (*lan-sp* :inner) (w (lan-read-sp)))
      (list (length v) w (lan-read-sp)))))
(defun lan-lets-ignore ()
  (let* ((v (make-array 3 :element-type 'fixnum :initial-element 4)) (unused 5) (s 0))
    (declare (ignore unused) (type fixnum s))
    (dotimes (i 3) (incf s (aref v i))) s))
(defun lan-lets-ignorable ()
  (let* ((v (make-array 3 :element-type 'double-float :initial-element 2d0)) (u 1) (s 0d0))
    (declare (ignorable u v) (double-float s))
    (dotimes (i 3) (incf s (aref v i))) s))
(defun lan-lets-dynamic-extent ()
  (let* ((v (make-array 3 :element-type 'fixnum :initial-element 3)) (s 0))
    (declare (dynamic-extent v))
    (dotimes (i 3) (incf s (aref v i))) s))
(defun lan-lets-order ()
  (setq *lan-log* nil)
  (let* ((v (progn (lan-note 1) (make-array 2 :element-type 'fixnum :initial-element 1))) (a (lan-note 2)) (b (lan-note (+ a 1))) (s (lan-note 0)))
    (list (reverse *lan-log*) (length v) a b s)))
(defun lan-let-order ()
  (setq *lan-log* nil)
  (let ((v (progn (lan-note 1) (make-array 2 :element-type 'fixnum :initial-element 1))) (a (lan-note 2)) (b (lan-note 3)) (s (lan-note 0)))
    (list (reverse *lan-log*) (length v) a b s)))
(defun lan-lets-closure ()
  (let* ((v (make-array 3 :element-type 'fixnum :initial-element 1)) (s 0) (f (lambda () (incf s (aref v 0)))))
    (funcall f) (funcall f) (incf s 10) (list s (funcall f))))
(defun lan-let-closure ()
  (let ((v (make-array 3 :element-type 'fixnum :initial-element 1)) (s 0))
    (let ((f (lambda () (incf s (aref v 0)))))
      (funcall f) (funcall f) (incf s 10) (list s (funcall f)))))
(defun lan-lets-setq ()
  (let* ((v (make-array 3 :element-type 'fixnum :initial-element 2)) (s 0) (k 5))
    (setq k (+ k 1)) (dotimes (i 3) (incf s (* k (aref v i)))) (setq v (make-array 2 :element-type 'fixnum :initial-element 9))
    (list s k (aref v 1))))
(defun lan-lets-single () (let* ((v (make-array 3 :element-type 'fixnum :initial-element 2))) (length v)))
(defun lan-lets-empty () (let* () 42))
(defun lan-let-empty () (let () (values 1 2)))
(defun lan-let-outer-name (v)
  (let ((v (make-array 3 :element-type 'fixnum :initial-element 1)) (w v)) (list (length v) w)))
(defun lan-let-init-mentions-later (w)
  (let ((v (make-array 3 :element-type 'fixnum :initial-element 1)) (s w)) (list (length v) s)))
(defun lan-let-mv () (let ((v (make-array 3 :element-type 'fixnum :initial-element 2)) (s 0)) (dotimes (i 3) (incf s (aref v i))) (values s (length v) (* s 2))))
(defun lan-lets-mv () (let* ((v (make-array 3 :element-type 'fixnum :initial-element 2)) (s 0)) (dotimes (i 3) (incf s (aref v i))) (values s (length v))))
(defun lan-lets-mv-init () (let* ((v (make-array 3 :element-type 'fixnum :initial-element 2)) (m (values 5 6)) (s 0)) (list m s (length v))))
(defun lan-let-type-decl ()
  (let ((v (make-array 4 :element-type 'double-float :initial-element 1.5d0)) (s 0d0))
    (declare (type (simple-array double-float (*)) v) (double-float s))
    (dotimes (i 4) (incf s (aref v i))) s))
(defun lan-lets-loop-sum (n) (let* ((v (make-array n :element-type 'fixnum :initial-element 3)) (s 0)) (loop for i below n do (incf s (aref v i))) s))
(defun lan-let-dim-guard (n) (let ((v (make-array n :element-type 'double-float :initial-element 0.5d0)) (s 0d0)) (dotimes (i n) (incf s (aref v i))) s))
(defun lan-lets-bit () (let* ((b (make-array 10 :element-type 'bit :initial-element 1)) (c 0)) (dotimes (i 10) (incf c (aref b i))) (setf (aref b 3) 0) (list c (count 1 b))))
(defun lan-lets-string-element () (let* ((s (make-array 3 :element-type 'character :initial-element #\a)) (n 0)) (incf n (length s)) (list s n)))
(defun lan-lets-aliased-array () (let* ((v (make-array 3 :element-type 'fixnum :initial-element 1)) (w v) (s 0)) (setf (aref w 1) 5) (dotimes (i 3) (incf s (aref v i))) s))
(defun lan-let-shadow-body () (let ((v (make-array 3 :element-type 'fixnum :initial-element 1)) (s 0)) (let ((v 5)) (incf s v)) (list s (length v))))
(defun lan-lets-labels () (let* ((v (make-array 3 :element-type 'fixnum :initial-element 1)) (s 0)) (labels ((add (x) (incf s (+ x (aref v 0))))) (add 1) (add 2)) s))
(defun lan-lets-return-from () (block b (let* ((v (make-array 3 :element-type 'fixnum :initial-element 1)) (s 0)) (dotimes (i 5) (incf s (aref v (mod i 3))) (when (= i 3) (return-from b s))) -1)))
(defun lan-lets-handler () (let* ((v (make-array 3 :element-type 'fixnum :initial-element 1)) (s 0)) (handler-case (progn (incf s (aref v 5)) s) (error () (list :err s)))))

(deftest let-array-nesting.lets-same-name
  (multiple-value-list (lan-lets-same-name))
  ((13 13)))

(deftest let-array-nesting.lets-special
  (multiple-value-list (lan-lets-special))
  ((1.0d0 1.0d0)))

(deftest let-array-nesting.let-special-parallel
  (multiple-value-list (lan-let-special-parallel))
  ((6 7)))

(deftest let-array-nesting.let-special-init-reads
  (multiple-value-list (lan-let-special-init-reads))
  ((2 :OUTER :INNER)))

(deftest let-array-nesting.lets-ignore
  (multiple-value-list (lan-lets-ignore))
  (12))

(deftest let-array-nesting.lets-ignorable
  (multiple-value-list (lan-lets-ignorable))
  (6.0d0))

(deftest let-array-nesting.lets-dynamic-extent
  (multiple-value-list (lan-lets-dynamic-extent))
  (9))

(deftest let-array-nesting.lets-order
  (multiple-value-list (lan-lets-order))
  (((1 2 3 0) 2 2 3 0)))

(deftest let-array-nesting.let-order
  (multiple-value-list (lan-let-order))
  (((1 2 3 0) 2 2 3 0)))

(deftest let-array-nesting.lets-closure
  (multiple-value-list (lan-lets-closure))
  ((12 13)))

(deftest let-array-nesting.let-closure
  (multiple-value-list (lan-let-closure))
  ((12 13)))

(deftest let-array-nesting.lets-setq
  (multiple-value-list (lan-lets-setq))
  ((36 6 9)))

(deftest let-array-nesting.lets-single
  (multiple-value-list (lan-lets-single))
  (3))

(deftest let-array-nesting.lets-empty
  (multiple-value-list (lan-lets-empty))
  (42))

(deftest let-array-nesting.let-empty
  (multiple-value-list (lan-let-empty))
  (1 2))

(deftest let-array-nesting.let-mv
  (multiple-value-list (lan-let-mv))
  (6 3 12))

(deftest let-array-nesting.lets-mv
  (multiple-value-list (lan-lets-mv))
  (6 3))

(deftest let-array-nesting.lets-mv-init
  (multiple-value-list (lan-lets-mv-init))
  ((5 0 3)))

(deftest let-array-nesting.let-type-decl
  (multiple-value-list (lan-let-type-decl))
  (6.0d0))

(deftest let-array-nesting.lets-bit
  (multiple-value-list (lan-lets-bit))
  ((10 9)))

(deftest let-array-nesting.lets-string-element
  (multiple-value-list (lan-lets-string-element))
  (("aaa" 3)))

(deftest let-array-nesting.lets-aliased-array
  (multiple-value-list (lan-lets-aliased-array))
  (7))

(deftest let-array-nesting.let-shadow-body
  (multiple-value-list (lan-let-shadow-body))
  ((5 3)))

(deftest let-array-nesting.lets-labels
  (multiple-value-list (lan-lets-labels))
  (5))

(deftest let-array-nesting.lets-return-from
  (multiple-value-list (lan-lets-return-from))
  (4))

(deftest let-array-nesting.lets-handler
  (multiple-value-list (lan-lets-handler))
  ((:ERR 0)))

(deftest let-array-nesting.let-outer-name
  (multiple-value-list (lan-let-outer-name 99))
  ((3 99)))

(deftest let-array-nesting.let-init-mentions-later
  (multiple-value-list (lan-let-init-mentions-later 77))
  ((3 77)))

(deftest let-array-nesting.lets-loop-sum
  (multiple-value-list (lan-lets-loop-sum 10))
  (30))

(deftest let-array-nesting.let-dim-guard
  (multiple-value-list (lan-let-dim-guard 4))
  (2.0d0))

