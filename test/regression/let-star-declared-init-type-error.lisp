;;; A variable bound by LET*, &AUX, &KEY or &OPTIONAL whose value is not of its declared type:
;;; the TYPE-ERROR carries that value as its datum, and an expected type that covers the
;;; declaration and does not hold the value, as for a variable bound by LET.

(defmacro %lsd-try (type form)
  `(handler-case (progn ,form :no-error)
     (type-error (c)
       (let ((datum (type-error-datum c)) (expected (type-error-expected-type c)))
         (list datum (typep datum expected) (and (subtypep ',type expected) t))))))

(defmacro %lsd-define (suffix type default use)
  (flet ((name (kind) (intern (format nil "%LSD-~a-~a" kind suffix))))
    `(progn
       (defun ,(name 'let) (x) (let ((k (car x))) (declare (type ,type k)) ,use))
       (defun ,(name 'let*) (x) (let* ((k (car x))) (declare (type ,type k)) ,use))
       (defun ,(name 'later) (x)
         (let* ((j x) (k (car j))) (declare (type ,type k)) (list ,use j)))
       (defun ,(name 'aux) (x &aux (k (car x))) (declare (type ,type k)) ,use)
       (defun ,(name 'key) (&key (k ,default)) (declare (type ,type k)) ,use)
       (defun ,(name 'opt) (&optional (k ,default)) (declare (type ,type k)) ,use)
       ;; A self tail call: the optional variable is bound in the shared body.
       (defun ,(name 'loop) (n &optional (k ,default))
         (declare (fixnum n) (type ,type k))
         (if (= n 0) ,use (,(name 'loop) (- n 1) k)))
       (defgeneric ,(name 'gf) (n &key k))
       (defmethod ,(name 'gf) ((n integer) &key (k ,default)) (declare (type ,type k)) ,use)
       (defun ,(name 'lambda) (x)
         (funcall (lambda (&key (k ,default)) (declare (type ,type k)) ,use) :k (car x)))
       (defun ,(name 'flet) (x)
         (flet ((f (&key (k ,default)) (declare (type ,type k)) ,use)) (f :k (car x))))
       (defun ,(name 'all) (v)
         (list (%lsd-try ,type (,(name 'let) (list v)))
               (%lsd-try ,type (,(name 'let*) (list v)))
               (%lsd-try ,type (,(name 'later) (list v)))
               (%lsd-try ,type (,(name 'aux) (list v)))
               (%lsd-try ,type (,(name 'key) :k v))
               (%lsd-try ,type (,(name 'opt) v))
               (%lsd-try ,type (,(name 'loop) 2 v))
               (%lsd-try ,type (,(name 'gf) 1 :k v))
               (%lsd-try ,type (,(name 'lambda) (list v)))
               (%lsd-try ,type (,(name 'flet) (list v)))))
       (defun ,(name 'wrong) (v)
         ;; NIL when every way of binding reports V; else what each gave.
         (let ((r (,(name 'all) v)))
           (unless (every (lambda (e) (equal e (list v nil t))) r) r)))
       (defun ,(name 'right) (v)
         (let ((r (,(name 'all) v)))
           (unless (every (lambda (e) (eq e :no-error)) r) r))))))

(%lsd-define fix fixnum 0 (+ k 1))
(%lsd-define u8 (unsigned-byte 8) 0 (+ k 1))
(%lsd-define s32 (signed-byte 32) 0 (* k 2))
(%lsd-define range (integer -5 100) 0 (- k 1))
(%lsd-define u64 (unsigned-byte 64) 0 (logand k 255))
(%lsd-define double double-float 0d0 (+ k 1d0))
(%lsd-define single single-float 0f0 (+ k 1f0))
(%lsd-define char character #\a (char-code k))

;;; An emit-free build interprets these functions, and the interpreter does not check the
;;; declaration of a LET or LET* variable (see docs/deviations.md).
(deftest-emitting-only let-star-declared-init-type-error.fixnum
  (list (%lsd-wrong-fix :a) (%lsd-wrong-fix "8080") (%lsd-wrong-fix nil) (%lsd-wrong-fix 1.5)
        (%lsd-wrong-fix (expt 2 70)) (%lsd-right-fix most-negative-fixnum))
  (nil nil nil nil nil nil))

(deftest-emitting-only let-star-declared-init-type-error.narrow-integers
  (list (%lsd-wrong-u8 :a) (%lsd-wrong-u8 300) (%lsd-wrong-u8 -1) (%lsd-wrong-u8 (expt 2 70)) (%lsd-right-u8 255)
        (%lsd-wrong-s32 "x") (%lsd-wrong-s32 2147483648) (%lsd-right-s32 -2147483648)
        (%lsd-wrong-range 1/2) (%lsd-wrong-range 101) (%lsd-right-range -5)
        (%lsd-wrong-u64 :a) (%lsd-wrong-u64 -1) (%lsd-wrong-u64 (expt 2 64)) (%lsd-right-u64 (1- (expt 2 64))))
  (nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil))

(deftest-emitting-only let-star-declared-init-type-error.floats-and-character
  (list (%lsd-wrong-double :a) (%lsd-wrong-double 1) (%lsd-wrong-double 1f0) (%lsd-right-double 2d0)
        (%lsd-wrong-single "x") (%lsd-wrong-single 1d0) (%lsd-right-single 2f0)
        (%lsd-wrong-char 1) (%lsd-wrong-char "a") (%lsd-wrong-char nil) (%lsd-right-char #\b))
  (nil nil nil nil nil nil nil nil nil nil nil))

;;; The init is a variable, or an earlier variable of the same LET*.
(defun %lsd-symbol (x)
  (let* ((k x) (j k)) (declare (fixnum j)) (+ j 1)))
(deftest let-star-declared-init-type-error.variable-init
  (list (%lsd-try fixnum (%lsd-symbol :a)) (%lsd-symbol 4))
  ((:a nil t) 5))

;;; No check where the declaration is trusted, or where the init is proved to be a fixnum.
(defun %lsd-safety-0 (x)
  (declare (optimize (safety 0)))
  (let* ((k (car x))) (declare (fixnum k)) (+ k 1)))
(defun %lsd-proved (v)
  (declare (type simple-vector v))
  (let* ((k (length v)) (j (ash k -1))) (declare (fixnum k j)) (+ k j)))
(deftest-emitting-only let-star-declared-init-type-error.no-check-added
  (flet ((checks (fn) (and (search "UnboxFixnumChecked" (%flat-text (dotcl:function-sil fn))) t)))
    (list (checks #'%lsd-safety-0) (checks #'%lsd-proved) (%lsd-safety-0 '(4)) (%lsd-proved (vector 1 2 3 4))))
  (nil nil 5 6))

(defun %lsd-loop (l n)
  (declare (fixnum n))
  (let ((s 0))
    (declare (fixnum s))
    (dotimes (i n s)
      (let* ((k (car l)) (j (cdr l))) (declare (fixnum k j)) (setq s (logand 65535 (+ s k j)))))))
(deftest-emitting-only let-star-declared-init-type-error.allocation
  (< (min-allocated-bytes (lambda () (%lsd-loop '(3 . 4) 100000))) 1000)
  t)
