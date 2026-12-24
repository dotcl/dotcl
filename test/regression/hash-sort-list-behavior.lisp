;;; Behaviour of hash-table lookup through boxed fixnum keys, growth, MAPHASH
;;; order, EQUAL / EQUALP on strings, and STABLE-SORT / :key.

(defun %hslb-boxed (n)
  (let ((v (make-array n)))
    (dotimes (i n)
      (setf (aref v i) i))
    v))

(deftest hash-sort-list-behavior.boxed-fixnum-lookup
  (let* ((stored (%hslb-boxed 8))
         (probe (%hslb-boxed 8))
         (eql-table (make-hash-table :test 'eql))
         (eq-table (make-hash-table :test 'eq))
         (equal-table (make-hash-table :test 'equal))
         (equalp-table (make-hash-table :test 'equalp)))
    (dotimes (i 8)
      (setf (gethash (aref stored i) eql-table) (* 10 i)
            (gethash (aref stored i) eq-table) (* 10 i)
            (gethash (aref stored i) equal-table) (* 10 i)
            (gethash (aref stored i) equalp-table) (* 10 i)))
    (list (loop for i below 8 collect (gethash (aref probe i) eql-table))
          (loop for i below 8 collect (gethash (aref probe i) eq-table))
          (loop for i below 8 collect (gethash (aref probe i) equal-table))
          (gethash (aref probe 3) equalp-table :missing)
          (gethash 100 equal-table :missing)
          (gethash 100 equalp-table :missing)))
  ((0 10 20 30 40 50 60 70)
   (0 10 20 30 40 50 60 70)
   (0 10 20 30 40 50 60 70)
   30 :missing :missing))

(deftest hash-sort-list-behavior.grow-past-rehash
  (let ((h (make-hash-table :test 'eql :size 4)))
    (dotimes (i 5000)
      (setf (gethash i h) (* i 2)))
    (let ((full (list (hash-table-count h)
                      (gethash 0 h)
                      (gethash 4999 h)
                      (gethash 5000 h :missing))))
      (dotimes (i 2500)
        (remhash (* 2 i) h))
      (list full
            (hash-table-count h)
            (gethash 0 h :missing)
            (gethash 1 h)
            (gethash 4999 h)
            (gethash 4998 h :missing))))
  ((5000 0 9998 :missing) 2500 :missing 2 9998 :missing))

(deftest hash-sort-list-behavior.maphash-order-after-remhash
  (let ((h (make-hash-table :test 'eql))
        (keys '()))
    (dotimes (i 8)
      (setf (gethash i h) (* i 10)))
    (remhash 2 h)
    (remhash 5 h)
    (maphash (lambda (k v) (declare (ignore v)) (push k keys)) h)
    (nreverse keys))
  (0 1 3 4 6 7))

(deftest hash-sort-list-behavior.equal-string-case
  (let ((e (make-hash-table :test 'equal))
        (p (make-hash-table :test 'equalp)))
    (setf (gethash "abc" e) 1
          (gethash "abc" p) 1)
    (list (gethash "ABC" e :missing)
          (gethash "aBc" e :missing)
          (gethash (copy-seq "abc") e :missing)
          (gethash "ABC" p :missing)
          (gethash (copy-seq "aBc") p :missing)))
  (:missing :missing 1 1 1))

(deftest hash-sort-list-behavior.stable-sort-equal-keys
  (let ((data (list (cons 1 :a) (cons 0 :b) (cons 1 :c)
                    (cons 0 :d) (cons 1 :e))))
    (let ((sorted (stable-sort (copy-list data) #'< :key #'car)))
      (list (mapcar #'car sorted)
            (mapcar #'cdr sorted))))
  ((0 0 1 1 1) (:b :d :a :c :e)))

(deftest hash-sort-list-behavior.sort-key-once
  (let* ((data (let ((l nil))
                 (dotimes (i 100) (push i l))
                 l))
         (calls 0)
         (sorted (sort data #'<
                       :key (lambda (x)
                              (incf calls)
                              x))))
    (list calls (length sorted) (car sorted) (car (last sorted))))
  (100 100 0 99))

;; Boxed fixnum keys against every kind of table, the other key types a fixnum could be confused with, and
;; the operations that change the table between lookups.
(defun %hslb-key (i) (let ((v (make-array 1))) (setf (aref v 0) i) (aref v 0)))

(deftest hash-sort-list-behavior.fixnum-edges
  (loop for test in '(eq eql equal equalp)
        collect (let ((h (make-hash-table :test test)))
                  (dolist (k (list 0 -1 1 most-positive-fixnum most-negative-fixnum 4611686018427387904))
                    (setf (gethash k h) (list k)))
                  (list (gethash (%hslb-key 0) h) (gethash (%hslb-key -1) h) (gethash (%hslb-key 1) h)
                        (car (gethash (%hslb-key most-positive-fixnum) h))
                        (car (gethash (%hslb-key most-negative-fixnum) h))
                        (car (gethash (%hslb-key 4611686018427387904) h))
                        (gethash (%hslb-key 2) h :none)
                        (hash-table-count h))))
  (((0) (-1) (1) 9223372036854775807 -9223372036854775808 4611686018427387904 :none 6)
   ((0) (-1) (1) 9223372036854775807 -9223372036854775808 4611686018427387904 :none 6)
   ((0) (-1) (1) 9223372036854775807 -9223372036854775808 4611686018427387904 :none 6)
   ((0) (-1) (1) 9223372036854775807 -9223372036854775808 4611686018427387904 :none 6)))

(deftest hash-sort-list-behavior.other-numbers-are-not-fixnum-keys
  (let ((l (make-hash-table :test 'eql)) (e (make-hash-table :test 'equal)) (p (make-hash-table :test 'equalp)))
    (dolist (h (list l e p)) (setf (gethash 1 h) :fixnum))
    (list (gethash (%hslb-key 1) l) (gethash 1.0 l :none) (gethash 1.0d0 l :none) (gethash (expt 10 30) l :none)
          (gethash 1.0 e :none)
          ;; EQUALP: 1 and 1.0 are the same key
          (gethash 1.0 p :none) (gethash (%hslb-key 1) p)))
  (:fixnum :none :none :none :none :fixnum :fixnum))

(deftest hash-sort-list-behavior.changes-between-lookups
  (let ((h (make-hash-table :test 'eql)))
    (dotimes (i 20) (setf (gethash i h) i))
    (let ((a (gethash (%hslb-key 7) h)))
      (setf (gethash 7 h) :new)
      (let ((b (gethash (%hslb-key 7) h)))
        (remhash 7 h)
        (let ((c (gethash (%hslb-key 7) h :gone)))
          (setf (gethash 7 h) :back)
          (let ((d (gethash (%hslb-key 7) h)))
            (clrhash h)
            (list a b c d (gethash (%hslb-key 7) h :cleared) (hash-table-count h)))))))
  (7 :new :gone :back :cleared 0))

(deftest hash-sort-list-behavior.synchronized-and-weak
  (let ((s (make-hash-table :test 'eql :synchronized t))
        (wv (make-hash-table :test 'eql :weakness :value))
        (wk (make-hash-table :test 'eql :weakness :key))
        (keep (list :keep)))
    (dotimes (i 5) (setf (gethash i s) i (gethash i wk) i))
    (setf (gethash 3 wv) keep)
    (list (gethash (%hslb-key 3) s) (gethash (%hslb-key 9) s :none)
          (gethash (%hslb-key 4) wk) (gethash (%hslb-key 3) wv) (gethash (%hslb-key 8) wv :none)))
  (3 :none 4 (:keep) :none))

(deftest hash-sort-list-behavior.get-and-multiple-values
  (let ((h (make-hash-table)))
    (setf (gethash 5 h) nil)
    (list (multiple-value-list (gethash (%hslb-key 5) h))
          (multiple-value-list (gethash (%hslb-key 6) h))
          (multiple-value-list (gethash (%hslb-key 6) h :d))))
  ((nil t) (nil nil) (:d nil)))
