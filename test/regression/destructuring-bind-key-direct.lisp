;;; DESTRUCTURING-BIND with &KEY looks the keys up and checks the keyword argument list with direct
;;; calls: no call of the Lisp checkers on the usual path. The bindings, the defaults, the errors and
;;; the order they are signalled in are the ones the Lisp checkers gave.

(setf dotcl:*save-sil* t)

(defvar *dbk-log* nil)
(defun %dbk-note (x) (push x *dbk-log*) x)

(defun dbk-key (l) (destructuring-bind (a &key (b 8) (c 9)) l (list a b c)))
(defun dbk-key-supplied (l) (destructuring-bind (&key (a 1 a-p) ((:bee b) 2 b-p) c) l (list a a-p b b-p c)))
(defun dbk-aok-pattern (l) (destructuring-bind (&key a &allow-other-keys) l (list a)))
(defun dbk-optkey (l) (destructuring-bind (a &optional (b 5) &key c) l (list a b c)))
(defun dbk-rest-key (l) (destructuring-bind (a &rest r &key b) l (list a r b)))
(defun dbk-nested (l) (destructuring-bind (a (b &key c) &key d) l (list a b c d)))
(defun dbk-aux (l) (destructuring-bind (a &key (b 2) &aux (z (+ a b))) l (list a b z)))
(defun dbk-whole (l) (destructuring-bind (&whole w a &key b) l (list w a b)))
(defun dbk-order (l) (destructuring-bind (&key (a (%dbk-note :a)) (b (%dbk-note :b))) l (list a b)))
(defun dbk-required (l) (destructuring-bind (a b c) l (list a b c)))
(defun dbk-too (l) (destructuring-bind (a &optional b) l (list a b)))

(deftest destructuring-bind-key-direct.bindings
  (list (dbk-key '(1)) (dbk-key '(1 :b 2)) (dbk-key '(1 :c 3 :b 2)) (dbk-key '(1 :b nil))
        (dbk-key-supplied '()) (dbk-key-supplied '(:a nil :bee 7 :c 3))
        (dbk-optkey '(1)) (dbk-optkey '(1 2)) (dbk-optkey '(1 2 :c 3))
        (dbk-rest-key '(1 :b 2)) (dbk-nested '(1 (2 :c 3) :d 4)) (dbk-aux '(1 :b 5)) (dbk-whole '(1 :b 2)))
  ((1 8 9) (1 2 9) (1 2 3) (1 nil 9) (1 nil 2 nil nil) (nil t 7 t 3)
   (1 5 nil) (1 2 nil) (1 2 3) (1 (:b 2) 2) (1 2 3 4) (1 5 6) ((1 :b 2) 1 2)))

(deftest destructuring-bind-key-direct.duplicates-and-allow-other-keys
  (list (dbk-key '(1 :b 2 :b 3)) (dbk-key '(1 :b 2 :c 3 :b 4 :c 5))
        (dbk-key '(1 :zzz 5 :allow-other-keys t)) (dbk-key '(1 :allow-other-keys t :zzz 5))
        (dbk-aok-pattern '(:a 1 :zzz 2)) (dbk-aok-pattern '(:zzz 2))
        (dbk-key '(1 :b 2 :allow-other-keys nil))
        (handler-case (dbk-key '(1 :allow-other-keys nil :allow-other-keys t :zzz 5)) (program-error () :error)))
  ((1 2 9) (1 2 3) (1 8 9) (1 8 9) (1) (nil) (1 2 9) :error))

(deftest destructuring-bind-key-direct.errors
  (list (handler-case (dbk-key '(1 :zzz 5)) (program-error () :unknown))
        (handler-case (dbk-key '(1 :b)) (program-error () :odd))
        (handler-case (dbk-key '(1 :b 2 :c)) (program-error () :odd))
        (handler-case (dbk-key '(1 7 8)) (program-error () :non-symbol))
        (dbk-key '(1 7 8 :allow-other-keys t))
        (handler-case (dbk-key '()) (program-error () :too-few))
        (handler-case (dbk-required '(1 2)) (program-error () :too-few))
        (handler-case (dbk-required '(1 2 3 4)) (program-error () :too-many))
        (handler-case (dbk-too '(1 2 3)) (program-error () :too-many))
        (handler-case (dbk-too '()) (program-error () :too-few)))
  (:unknown :odd :odd :non-symbol (1 8 9) :too-few :too-few :too-many :too-many :too-few))

(deftest destructuring-bind-key-direct.errors-come-before-defaults
  (progn (setq *dbk-log* nil)
         (list (handler-case (dbk-order '(:zzz 1)) (program-error () :error)) (reverse *dbk-log*)
               (dbk-order '(:b 2)) (reverse *dbk-log*)))
  (:error nil (:a 2) (:a)))

(deftest destructuring-bind-key-direct.threads
  (let ((ts (loop repeat 4 collect (dotcl:make-thread (lambda () (let ((s 0)) (dotimes (i 2000) (incf s (second (dbk-key (list i :b 1))))) s))))))
    (mapcar #'dotcl-internal::%thread-join ts))
  (2000 2000 2000 2000))

(defun %dbk-count (needle fn)
  (let ((s (%flat-text (dotcl:function-sil fn))) (n 0) (p 0))
    (loop (let ((q (search needle s :start2 p))) (if q (setf n (1+ n) p (1+ q)) (return n))))))

;; the keys are found, and the list checked, by direct calls; the Lisp checkers are not on the usual path
(deftest-compiled-only destructuring-bind-key-direct.direct-calls
  (list (%dbk-count "DbKeyFind" #'dbk-key) (%dbk-count "DbKeyOk" #'dbk-key)
        (%dbk-count "DB-KEY-TAIL" #'dbk-key) (%dbk-count "CHECK-KEY-LIST" #'dbk-key)
        (%dbk-count "DbKeyFind" #'dbk-key-supplied) (%dbk-count "DbKeyOk" #'dbk-aok-pattern))
  (2 1 0 0 3 1))

(setf dotcl:*save-sil* nil)
