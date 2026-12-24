;;; A CASE / COND / IF compiled for one value leaves one value at its end: each arm was compiled for one,
;;; so the join does not unwrap again at every nesting level. The values a clause returns reach the
;;; caller as before: one in a single-value position, all of them in a tail or multiple-value position.

(setf dotcl:*save-sil* t)

(defun csv-case (k)
  (case k (0 (values)) (1 :one) (2 (values :a :b)) (3 (values :a :b :c)) (4 nil) ((5 6) (values 5 6)) (t (values :d :e))))
(defun csv-case-single (k) (let ((x (csv-case k))) x))
(defun csv-case-list (k) (multiple-value-list (csv-case k)))
(defun csv-case-arg (k) (list (case k (1 (values :a :b)) (t (values :c :d))) 7))
(defun csv-case-arith (k) (declare (fixnum k)) (+ 100 (case (logand k 3) (0 10) (1 11) (2 12) (t 13))))
(defun csv-cond (k)
  (cond ((eql k 0) (values 0 :zero)) ((eql k 1)) ((eql k 2) (values)) ((and (eql k 3) :three)) ((eql k 4) (values 1 2 3)) (t (values :x :y))))
(defun csv-cond-arg (k)
  (list (cond ((eql k 0) (values 0 :zero)) ((eql k 1)) ((eql k 2) (values)) ((and (eql k 3) :three)) ((eql k 4) (values 1 2 3)) (t (values :x :y))) 7))
(defun csv-cond-single (k) (let ((x (csv-cond k))) x))
(defun csv-cond-list (k) (multiple-value-list (csv-cond k)))
(defun csv-if (k) (if (eql k 1) (values :a :b) (if (eql k 2) (values :c :d) (values :e :f))))
(defun csv-if-single (k) (list (csv-if k) (csv-if 1)))
(defun csv-if-no-else (k) (list (if (eql k 1) (values 1 2)) (multiple-value-list (if (eql k 1) (values 1 2)))))
(defun csv-ecase (k) (ecase k (1 (values :a :b)) (2 (values :c :d))))
(defun csv-nested (k) (list (cond ((eql k 1) (case k (1 (values :a :b)))) (t (if k (values :c :d) :none))) (multiple-value-list (cond ((eql k 1) (case k (1 (values :a :b)))) (t (values :e :f))))))
(defun csv-setf (k) (let ((v nil)) (setf v (case k (1 (values :a :b)) (t (values :c :d)))) v))
(defun csv-macrolet (k) (macrolet ((cond (&rest clauses) `(values ,(length clauses) :shadowed))) (multiple-value-list (let ((x (cond (k :a) (t :b)))) (values x 9)))))

(deftest case-clause-single-value.case
  (list (mapcar #'csv-case-single '(0 1 2 3 4 5 9)) (mapcar #'csv-case-list '(0 1 2 3 4 5 9))
        (csv-case-arg 1) (csv-case-arg 2) (mapcar #'csv-case-arith '(0 1 2 3 4)))
  ((nil :one :a :a nil 5 :d)
   (nil (:one) (:a :b) (:a :b :c) (nil) (5 6) (:d :e))
   (:a 7) (:c 7) (110 111 112 113 110)))

(deftest case-clause-single-value.cond
  (list (mapcar #'csv-cond-single '(0 1 2 3 4 9)) (mapcar #'csv-cond-list '(0 1 2 3 4 9)))
  ((0 t nil :three 1 :x) ((0 :zero) (t) nil (:three) (1 2 3) (:x :y))))

(deftest case-clause-single-value.if
  (list (csv-if-single 1) (csv-if-single 5) (csv-if-no-else 1) (csv-if-no-else 0)
        (multiple-value-list (csv-if 1)) (multiple-value-list (csv-if 2)) (multiple-value-list (csv-if 3)))
  ((:a :a) (:e :a) (1 (1 2)) (nil (nil)) (:a :b) (:c :d) (:e :f)))

(deftest case-clause-single-value.ecase-nested-and-setf
  (list (multiple-value-list (csv-ecase 1)) (multiple-value-list (csv-ecase 2))
        (handler-case (csv-ecase 3) (error () :error))
        (csv-nested 1) (csv-nested 2) (csv-nested nil) (csv-setf 1) (csv-setf 2))
  ((:a :b) (:c :d) :error (:a (:a :b)) (:c (:e :f)) (:none (:e :f)) :a :c))

(deftest case-clause-single-value.shadowed-cond
  (csv-macrolet 5)
  (2 9))

(defun %csv-count (needle fn)
  (let ((s (%flat-text (dotcl:function-sil fn))) (n 0) (p 0))
    (loop (let ((q (search needle s :start2 p))) (if q (setf n (1+ n) p (1+ q)) (return n))))))

;; one unwrap after the join, not one for each clause that was walked past
(deftest-compiled-only case-clause-single-value.one-unwrap
  (list (<= (%csv-count "UnwrapMv" #'csv-case-arith) 1) (<= (%csv-count "UnwrapMv" #'csv-cond-arg) 4))
  (t t))

(setf dotcl:*save-sil* nil)
