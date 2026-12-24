;;; (MULTIPLE-VALUE-BIND (A B C D) (COND ... (VALUES ...)) BODY): the branches that end in VALUES store
;;; into temporaries and the variables are bound from those, with no values captured and read back.
;;; The bindings are the ones the values give: a branch with fewer values leaves the rest NIL, one with
;;; more drops the extra (still evaluating them), a branch that is not a VALUES form gives its values.

(setf dotcl:*save-sil* t)

(defvar *mbv-log* nil)
(defun %mbv-note (x) (push x *mbv-log*) x)

(defun mbv-cond (x)
  (multiple-value-bind (a b c) (cond ((eql x 0) (values))
                                     ((eql x 1) (values :one))
                                     ((eql x 2) (values :a :b))
                                     ((eql x 3) (values :a :b :c))
                                     ((eql x 4) (values :a :b :c :d :e))
                                     ((eql x 5) :single)
                                     ((eql x 6) (floor 17 5))
                                     ((eql x 7) nil)
                                     ((eql x 8) x)
                                     (t (values 100 200 300)))
    (list a b c)))
(defun mbv-cond-open (x)
  (multiple-value-bind (a b) (cond ((eql x 1) (values 1 2)) ((eql x 2) (values 3 4)))
    (list a b)))
(defun mbv-cond-test-only (x)
  (multiple-value-bind (a b) (cond ((eql x 1) (values 1 2)) (x) (t (values 8 9)))
    (list a b)))
(defun mbv-if (x)
  (multiple-value-bind (a b) (if x (values :yes :y) (values :no))
    (list a b)))
(defun mbv-if-open (x)
  (multiple-value-bind (a b) (if x (values :yes :y))
    (list a b)))
(defun mbv-progn (x)
  (multiple-value-bind (a b) (progn (%mbv-note x) (values x (1+ x)))
    (list a b)))
(defun mbv-let (x)
  (multiple-value-bind (a b) (let ((y (* x 2))) (declare (fixnum y)) (values y (1+ y)))
    (list a b)))
(defun mbv-when (x)
  (multiple-value-bind (a b) (when (> x 0) (values :pos x))
    (list a b)))
(defun mbv-unless (x)
  (multiple-value-bind (a b) (unless (> x 0) (values :nonpos x))
    (list a b)))
(defun mbv-case (x)
  (multiple-value-bind (a b) (case x (1 (values :one 1)) ((2 3) (values :few x)) (t (values :many x)))
    (list a b)))
(defun mbv-ecase (x)
  (multiple-value-bind (a b) (ecase x (:p (values 1 2)) (:q (values 3 4)))
    (list a b)))
(defun mbv-typecase (x)
  (multiple-value-bind (a b) (typecase x (integer (values :int x)) (string (values :str (length x))) (t (values :other nil)))
    (list a b)))
(defun mbv-nested (x)
  (multiple-value-bind (a b c) (cond ((> x 10) (if (> x 20) (values :big x 1) (progn (%mbv-note :mid) (values :mid x))))
                                     (t (let ((z (1+ x))) (values :small z z))))
    (list a b c)))
(defun mbv-order (x)
  (setq *mbv-log* nil)
  (multiple-value-bind (a b) (cond ((> x 0) (values (%mbv-note :first) (%mbv-note :second) (%mbv-note :third)))
                                   (t (values (%mbv-note :neg))))
    (list a b (reverse *mbv-log*))))
(defun mbv-typed (x)
  (declare (fixnum x))
  (multiple-value-bind (a b c d) (cond ((< x 0) (values 0 0 0 0)) ((< x 100) (values x (1+ x) (+ x 2) (+ x 3))) (t (values 1 2 3 4)))
    (declare (type (unsigned-byte 32) a b c d))
    (logxor a b c d)))
(defun mbv-typed-open (x)
  (declare (fixnum x))
  (multiple-value-bind (a b) (cond ((< x 0) (values 1 2)) ((< x 100) (values x 5)))
    (declare (type (or null fixnum) a b))
    (list a b)))
(defun mbv-closure (x)
  (multiple-value-bind (a b) (if x (values 1 2) (values 3 4))
    (let ((f (lambda () (incf a b))))
      (funcall f) (funcall f)
      (list a b))))
(defun mbv-body-setq (x)
  (multiple-value-bind (a b) (cond (x (values 1 2)) (t (values 3 4)))
    (setq a (+ a 10) b (+ b 20))
    (list a b)))

(deftest mvb-branch-values.counts
  (list (mapcar #'mbv-cond '(0 1 2 3 4 5 7 8 9))
        (mbv-cond 6))
  (((nil nil nil) (:one nil nil) (:a :b nil) (:a :b :c) (:a :b :c) (:single nil nil) (nil nil nil) (8 nil nil) (100 200 300))
   (3 2 nil)))

(deftest mvb-branch-values.open-and-missing
  (list (mbv-cond-open 1) (mbv-cond-open 2) (mbv-cond-open 3)
        (mbv-cond-test-only 1) (mbv-cond-test-only :other) (mbv-cond-test-only nil)
        (mbv-if t) (mbv-if nil) (mbv-if-open t) (mbv-if-open nil)
        (mbv-when 5) (mbv-when 0) (mbv-unless 0) (mbv-unless 5))
  ((1 2) (3 4) (nil nil) (1 2) (:other nil) (8 9) (:yes :y) (:no nil) (:yes :y) (nil nil)
   (:pos 5) (nil nil) (:nonpos 0) (nil nil)))

(deftest mvb-branch-values.other-operators
  (list (mbv-progn 3) (mbv-let 4) (mbv-case 1) (mbv-case 3) (mbv-case 9)
        (mbv-ecase :p) (mbv-ecase :q) (handler-case (mbv-ecase :r) (error () :error))
        (mbv-typecase 5) (mbv-typecase "abc") (mbv-typecase 'x)
        (mbv-nested 25) (mbv-nested 15) (mbv-nested 3))
  ((3 4) (8 9) (:one 1) (:few 3) (:many 9) (1 2) (3 4) :error
   (:int 5) (:str 3) (:other nil) (:big 25 1) (:mid 15 nil) (:small 4 4)))

(deftest mvb-branch-values.order-of-evaluation
  (list (mbv-order 1) (mbv-order -1))
  ((:first :second (:first :second :third)) (:neg nil (:neg))))

(deftest mvb-branch-values.declared-types
  (list (mbv-typed -5) (mbv-typed 7) (mbv-typed 500)
        (mbv-typed-open -1) (mbv-typed-open 3) (mbv-typed-open 200))
  (0 12 4 (1 2) (3 5) (nil nil)))

(deftest mvb-branch-values.variables-are-ordinary
  (list (mbv-closure t) (mbv-closure nil) (mbv-body-setq t) (mbv-body-setq nil))
  ((5 2) (11 4) (11 22) (13 24)))

(deftest mvb-branch-values.errors-and-non-local-exits
  (list (handler-case (multiple-value-bind (a b) (cond ((> (random 1) 5) (values 1 2)) (t (error "branch"))) (list a b))
          (error () :error))
        (catch :out (multiple-value-bind (a b) (cond (t (throw :out :thrown))) (list a b)))
        (block nil (multiple-value-bind (a b) (cond (t (return :returned))) (list a b)))
        ;; a branch whose values come from a call
        (flet ((two () (values :x :y)))
          (multiple-value-bind (a b c) (cond ((> (random 1) 5) (values 1 2 3)) (t (two))) (list a b c))))
  (:error :thrown :returned (:x :y nil)))

(deftest mvb-branch-values.threads
  (let ((ts (loop repeat 4 collect (dotcl:make-thread (lambda () (let ((s 0)) (dotimes (i 2000) (incf s (mbv-typed (mod i 150)))) s))))))
    (let ((rs (mapcar #'dotcl-internal::%thread-join ts)))
      (list (length (remove-duplicates rs)) (> (first rs) 0))))
  (1 t))

(defun %mbv-count (needle fn)
  (let ((s (%flat-text (dotcl:function-sil fn))) (n 0) (p 0))
    (loop (let ((q (search needle s :start2 p))) (if q (setf n (1+ n) p (1+ q)) (return n))))))

;; the values are not captured and read back
(deftest-compiled-only mvb-branch-values.no-capture
  (list (%mbv-count "CaptureForBind" #'mbv-cond-open) (%mbv-count "CaptureForBind" #'mbv-if)
        (%mbv-count "CaptureForBind" #'mbv-typed) (%mbv-count "CaptureForBind" #'mbv-case)
        (%mbv-count "CaptureForBind" #'mbv-nested)
        ;; the one branch that is a call stores its values the way MULTIPLE-VALUE-SETQ does
        (%mbv-count "CaptureForBind" #'mbv-cond))
  (0 0 0 0 0 1))

(setf dotcl:*save-sil* nil)
