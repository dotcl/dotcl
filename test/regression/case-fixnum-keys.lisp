;;; CASE on integer keys compares the key against each literal as an immediate: a key known to be a
;;; fixnum is not boxed to be compared, and one that is not (an element of a vector, a call result) is
;;; tested by one call per clause that takes the literal as an int. The answers are those of EQL.

(setf dotcl:*save-sil* t)

(defun cfk-typed (n) (declare (fixnum n))
  (case (logand n 7) (0 :zero) (1 :one) (2 :two) ((3 4) :three-four) (5 :five) (6 :six) (t :other)))
(defun cfk-untyped (x)
  (case x (0 :zero) (1 :one) (-1 :minus-one) (2147483647 :int32-max) (-2147483648 :int32-min)
    (4294967296 :beyond-int32) ((10 20 30) :tens) (#\a :char-a) (:k :keyword) (t :other)))
(defun cfk-negative-typed (n) (declare (fixnum n))
  (case n (-5 :minus-five) (-1 :minus-one) (0 :zero) (t :other)))
(defun cfk-ecase (x) (ecase x (1 :one) (2 :two)))
(defun cfk-no-else (x) (case x (1 :one) (2 :two)))
(defun cfk-empty-body (x) (case x (1) (2 :two)))
(defun cfk-values (x) (case x (1 (values :a :b)) (t (values :c :d :e))))
(defun cfk-mv-key () (case (values 3 4) (3 :three) (4 :four) (t :other)))
(defun cfk-side-effect (log)
  (case (progn (push :key log) 2) (1 (push :one log) :one) (2 (push :two log) (list :two (reverse log)))))
(defun cfk-big (x) (declare (type (unsigned-byte 62) x))
  (case x (0 :zero) (1099511627776 :two-pow-40) (t :other)))

(deftest case-fixnum-keys.typed-key
  (mapcar #'cfk-typed '(0 1 2 3 4 5 6 7 8 15 -1 -8))
  (:zero :one :two :three-four :three-four :five :six :other :zero :other :other :zero))

(deftest case-fixnum-keys.untyped-key
  (list (mapcar #'cfk-untyped '(0 1 -1 2147483647 -2147483648 4294967296 10 20 30 99))
        (cfk-untyped #\a) (cfk-untyped :k) (cfk-untyped 1.0) (cfk-untyped 1.0d0) (cfk-untyped 0.0)
        (cfk-untyped nil) (cfk-untyped "0") (cfk-untyped (list 0)) (cfk-untyped 18446744073709551616))
  ((:zero :one :minus-one :int32-max :int32-min :beyond-int32 :tens :tens :tens :other)
   :char-a :keyword :other :other :other :other :other :other :other))

(deftest case-fixnum-keys.negative-and-large
  (list (mapcar #'cfk-negative-typed '(-5 -1 0 5 -6)) (cfk-big 0) (cfk-big 1099511627776) (cfk-big 3))
  ((:minus-five :minus-one :zero :other :other) :zero :two-pow-40 :other))

(deftest case-fixnum-keys.ecase-and-fall-through
  (list (cfk-ecase 1) (cfk-ecase 2) (handler-case (cfk-ecase 3) (error () :error))
        (cfk-no-else 1) (cfk-no-else 9) (cfk-empty-body 1) (cfk-empty-body 2) (cfk-empty-body 3))
  (:one :two :error :one nil nil :two nil))

(deftest case-fixnum-keys.values-and-effects
  (list (multiple-value-list (cfk-values 1)) (multiple-value-list (cfk-values 2)) (cfk-mv-key) (cfk-side-effect nil))
  ((:a :b) (:c :d :e) :three (:two (:key :two))))

(deftest case-fixnum-keys.threads
  (let ((ts (loop repeat 4 collect (dotcl:make-thread (lambda () (let ((s 0)) (dotimes (i 2000) (when (eq (cfk-typed i) :three-four) (incf s))) s))))))
    (mapcar #'dotcl-internal::%thread-join ts))
  (500 500 500 500))

(defun %cfk-count (needle fn)
  (let ((s (%flat-text (dotcl:function-sil fn))) (n 0) (p 0))
    (loop (let ((q (search needle s :start2 p))) (if q (setf n (1+ n) p (1+ q)) (return n))))))

;; no generic EQL per clause: a typed key compares as integers, an untyped one by the int call
(deftest-compiled-only case-fixnum-keys.no-generic-eql
  (list (%cfk-count "IsTrueEql)" #'cfk-typed) (%cfk-count "IsTrueEql)" #'cfk-negative-typed)
        (%cfk-count "IsTrueEql)" #'cfk-untyped) (> (%cfk-count "IsTrueEqlInt" #'cfk-untyped) 4))
  (0 0 1 t))

(setf dotcl:*save-sil* nil)
