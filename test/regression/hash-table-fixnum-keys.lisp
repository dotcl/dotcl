(require "dotcl-thread")

;;; Hash tables with fixnum keys (the commonest key): the comparer hashes and compares two fixnums by value
;;; before any type test (a counting loop over an EQL table, 9% on a small aggregation). Same answers for every
;;; test, key and way of filling the table. Expected values from SBCL.

(defun %hk-fill (test)
  (let ((h (make-hash-table :test test)))
    (dolist (k (list 0 1 -1 255 256 1000 -1000 4611686018427387903 -4611686018427387904 1.0 #\a 'a "a" 1/2
                     (expt 10 30) (- (expt 10 30))))
      (setf (gethash k h) (list :v k)))
    h))

(deftest hash-table-fixnum-keys.each-test
  (flet ((probe (test)
           (let ((h (%hk-fill test)))
             (list (hash-table-count h)
                   (gethash 0 h) (gethash 1 h) (gethash -1 h) (gethash 256 h) (gethash 257 h)
                   (gethash 4611686018427387903 h) (gethash (1+ 4611686018427387903) h)
                   (gethash 1.0 h) (gethash 1 h) (gethash #\a h) (gethash 97 h)
                   (gethash (expt 10 30) h) (gethash (* (expt 10 15) (expt 10 15)) h)
                   (progn (setf (gethash 256 h) :new) (gethash 256 h))
                   (progn (remhash 1000 h) (gethash 1000 h))
                   (hash-table-count h)))))
    (list (probe 'eql) (probe 'equal) (probe 'equalp)))
  ((16 (:v 0) (:v 1) (:v -1) (:v 256) nil (:v 4611686018427387903) nil (:v 1.0) (:v 1) (:v #\a) nil
    (:v 1000000000000000000000000000000) (:v 1000000000000000000000000000000) :new nil 15)
   (16 (:v 0) (:v 1) (:v -1) (:v 256) nil (:v 4611686018427387903) nil (:v 1.0) (:v 1) (:v #\a) nil
    (:v 1000000000000000000000000000000) (:v 1000000000000000000000000000000) :new nil 15)
   (15 (:v 0) (:v 1.0) (:v -1) (:v 256) nil (:v 4611686018427387903) nil (:v 1.0) (:v 1.0) (:v #\a) nil
    (:v 1000000000000000000000000000000) (:v 1000000000000000000000000000000) :new nil 14)))

(deftest hash-table-fixnum-keys.eq-table
  (let ((h (make-hash-table :test 'eq)))
    (dolist (k (list 0 1 -1 255 256 1000 4611686018427387903 'a #\a))
      (setf (gethash k h) (list :v k)))
    (list (hash-table-count h) (gethash 0 h) (gethash 256 h) (gethash 1000 h) (gethash 4611686018427387903 h)
          (gethash 257 h) (gethash 'a h) (gethash #\a h) (gethash 1 h)))
  (9 (:v 0) (:v 256) (:v 1000) (:v 4611686018427387903) nil (:v a) (:v #\a) (:v 1)))

(deftest hash-table-fixnum-keys.eql-equal-keep-types-apart
  (flet ((probe (test)
           (let ((h (make-hash-table :test test)))
             (setf (gethash 1 h) :fix (gethash 1.0 h) :single (gethash 1.0d0 h) :double (gethash #\a h) :char)
             (list (hash-table-count h) (gethash 1 h) (gethash 1.0 h) (gethash 1.0d0 h) (gethash #\a h) (gethash 97 h)))))
    (list (probe 'eql) (probe 'equal) (probe 'equalp)))
  ((4 :fix :single :double :char nil)
   (4 :fix :single :double :char nil)
   (2 :double :double :double :char nil)))

(deftest hash-table-fixnum-keys.update-in-place-and-index
  (let ((h (make-hash-table)))
    (dotimes (i 2000) (setf (gethash i h) i))
    (let ((sum 0))
      (dotimes (i 2000) (incf sum (gethash i h)))
      (dotimes (i 2000) (incf (gethash (mod i 100) h 0) 1000))
      (dotimes (i 100) (remhash (* 2 i) h))
      (list sum (hash-table-count h) (gethash 0 h) (gethash 1 h) (gethash 2 h) (gethash 101 h) (gethash 1999 h)
            (let ((n 0)) (maphash (lambda (k v) (declare (ignore v)) (when (zerop (mod k 7)) (incf n))) h) n))))
  (1999000 1900 nil 20001 nil 101 1999 271))

(deftest hash-table-fixnum-keys.weak-and-user-hash
  (let ((w (make-hash-table :weakness :key))
        (u (make-hash-table :test 'equal)))
    (dotimes (i 50) (setf (gethash i w) i (gethash (- i) u) i))
    (list (gethash 7 w) (gethash 49 w) (gethash 50 w) (gethash -7 u) (gethash 7 u) (hash-table-count u)))
  (7 49 nil 7 nil 50))

(defun %hk-numeric-hashes () (dotnet:static "DotCL.LispHashTable" "GetNumericKeyHashes"))

;; A fixnum key takes the fast hash: none of these touches the general numeric hash.
(deftest-compiled-only hash-table-fixnum-keys.fast-hash
  (let ((h (make-hash-table)) (n0 (%hk-numeric-hashes)))
    (dotimes (i 1000) (setf (gethash (mod i 97) h) i))
    (dotimes (i 1000) (incf (gethash (mod i 97) h 0)))
    (let ((s 0)) (dotimes (i 1000) (incf s (gethash (mod i 97) h 0))) (remhash 5 h) (list (plusp s) (- (%hk-numeric-hashes) n0))))
  (t 0))

;; Other number and character keys still take the general one
(deftest-compiled-only hash-table-fixnum-keys.general-hash-still-used
  (let ((h (make-hash-table)) (n0 (%hk-numeric-hashes)))
    (setf (gethash 1.5d0 h) 1 (gethash #\a h) 2 (gethash (expt 10 30) h) 3)
    (list (gethash 1.5d0 h) (gethash #\a h) (gethash (expt 10 30) h) (> (- (%hk-numeric-hashes) n0) 5)))
  (1 2 3 t))

;; A strong table's dictionary calls the standard comparer itself (one interface call per hash and per
;; comparison); a wrapper in between cost 20-28% of a store into an existing key.
(defun %hk-comparer (table) (dotnet:static "DotCL.LispHashTable" "DictComparerTypeName" table))
(deftest-compiled-only hash-table-fixnum-keys.comparer-is-direct
  (list (%hk-comparer (make-hash-table)) (%hk-comparer (make-hash-table :test 'eq))
        (%hk-comparer (make-hash-table :test 'equal)) (%hk-comparer (make-hash-table :test 'equalp))
        (%hk-comparer (make-hash-table :weakness :value)) (%hk-comparer (make-hash-table :synchronized t))
        (%hk-comparer (make-hash-table :weakness :key)))
  ("LispEqualityComparer" "LispEqualityComparer" "LispEqualityComparer" "LispEqualityComparer"
   "LispEqualityComparer" "LispEqualityComparer" "WeakKeyComparer"))

;; Storing into an existing key, through every test and kind of table, keeps the semantics
(deftest hash-table-fixnum-keys.store-into-existing
  (flet ((run (&rest args)
           (let ((h (apply #'make-hash-table args)))
             (dotimes (i 100) (setf (gethash i h) i))
             (dotimes (i 300) (setf (gethash (mod i 100) h) (+ 1000 i)))
             (dotimes (i 100) (incf (gethash i h 0)))
             (list (hash-table-count h) (gethash 0 h) (gethash 57 h) (gethash 99 h) (gethash 100 h)))))
    (list (run) (run :test 'eq) (run :test 'equal) (run :test 'equalp)
          (run :synchronized t) (run :weakness :value) (run :weakness :key)))
  (#1=(100 1201 1258 1300 nil) #1# #1# #1# #1# #1# #1#))

;; A string key of an EQUAL table is hashed from its characters and compared by them directly: neither the general
;; EQUAL hash nor the EQUAL test delegate runs (a lookup in a table of words 37 -> 30 ns, counting words -12%).
(defun %hk-general-hashes () (dotnet:static "DotCL.LispHashTable" "GetGeneralEqualHashes"))
(defun %hk-equal-tests () (dotnet:static "DotCL.LispHashTable" "GetEqualTestCalls"))
(deftest-compiled-only hash-table-fixnum-keys.string-keys-direct
  (let ((h (make-hash-table :test 'equal)) (words (vector "alpha" "beta" "gamma" "delta"))
        (g0 (%hk-general-hashes)) (e0 (%hk-equal-tests)))
    (dotimes (i 3000) (incf (gethash (copy-seq (svref words (mod i 4))) h 0)))
    (dotimes (i 1000) (setf (gethash (svref words (mod i 4)) h) i))
    (dotimes (i 1000) (gethash (svref words (mod i 4)) h))
    (list (hash-table-count h) (- (%hk-general-hashes) g0) (- (%hk-equal-tests) e0)))
  (4 0 0))

;; Other EQUAL keys still take the general hash and test
(deftest-compiled-only hash-table-fixnum-keys.other-equal-keys-general
  (let ((h (make-hash-table :test 'equal)) (g0 (%hk-general-hashes)) (e0 (%hk-equal-tests)))
    (setf (gethash (list 1 "a") h) 1 (gethash (vector 1 2) h) 2 (gethash 1.5 h) 3)
    (list (gethash (list 1 "a") h) (gethash 1.5 h) (gethash (vector 1 2) h)
          (> (- (%hk-general-hashes) g0) 4) (> (- (%hk-equal-tests) e0) 0)))
  (1 3 nil t t))

;; Strings of every kind, found in an EQUAL table by their characters
(deftest hash-table-fixnum-keys.string-kinds
  (let ((h (make-hash-table :test 'equal)))
    (setf (gethash "abc" h) 1 (gethash "" h) 2 (gethash (string (code-char 233)) h) 3)
    (list (gethash "abc" h) (gethash (copy-seq "abc") h) (gethash (coerce "abc" 'base-string) h)
          (gethash (make-array 3 :element-type 'character :adjustable t :fill-pointer 3 :initial-contents "abc") h)
          (gethash (let ((s (make-string 3 :initial-element #\a))) (setf (char s 1) #\b (char s 2) #\c (char s 0) #\a) s) h)
          (gethash "ABC" h) (gethash "ab" h) (gethash "abcd" h) (gethash "" h) (gethash (string (code-char 233)) h)
          (gethash 'abc h) (gethash #\a h)))
  (1 1 1 1 1 nil nil nil 2 3 nil nil))

;; INCF / DECF of an existing fixnum key (in place through the fixnum index): same results through every kind of
;; table and every way of reading the table afterwards. Expected values from SBCL.
(defun %hk-incf-table (&rest args)
  (let ((h (apply #'make-hash-table args)))
    (dotimes (i 50) (setf (gethash i h) i))
    (gethash 7 h)                                  ; builds the fixnum index of a table that has one
    (dotimes (i 200) (incf (gethash (mod i 60) h 0) 10))
    (dotimes (i 20) (decf (gethash i h 0) 3))
    h))
(defun %hk-sum (h) (let ((s 0)) (maphash (lambda (k v) (declare (ignore k)) (incf s v)) h) s))

(deftest hash-table-fixnum-keys.incf-in-place
  (flet ((probe (&rest args)
           (let ((h (apply #'%hk-incf-table args)))
             (list (hash-table-count h) (gethash 0 h) (gethash 7 h) (gethash 25 h) (gethash 49 h) (gethash 55 h) (gethash 60 h)
                   (%hk-sum h)))))
    (list (probe) (probe :test 'eql) (probe :test 'equal) (probe :test 'equalp) (probe :test 'eq)
          (probe :synchronized t) (probe :weakness :key) (probe :weakness :value) (probe :weakness :key-and-value)))
  (#1=(60 37 44 55 79 30 nil 3165) #1# #1# #1# #1# #1# #1# #1# #1#))

(deftest hash-table-fixnum-keys.incf-mixed-keys-and-values
  (let ((h (make-hash-table :test 'equal)))
    (setf (gethash 1 h) 10 (gethash 1.0 h) 20 (gethash "k" h) 30 (gethash 'a h) 40)
    (gethash 1 h)
    (incf (gethash 1 h)) (incf (gethash 1.0 h) 2.5) (incf (gethash "k" h) 5) (incf (gethash 'a h) -4) (incf (gethash 2 h 0) 7)
    (setf (gethash 3 h) 1)
    (incf (gethash 3 h) (expt 2 70))
    (setf (gethash 4 h) most-positive-fixnum)
    (incf (gethash 4 h))
    (setf (gethash 5 h) 1/2)
    (incf (gethash 5 h) 1/3)
    (list (gethash 1 h) (gethash 1.0 h) (gethash "k" h) (gethash 'a h) (gethash 2 h) (gethash 3 h)
          (= (gethash 4 h) (1+ most-positive-fixnum)) (gethash 5 h) (hash-table-count h)
          (handler-case (progn (setf (gethash 6 h) :not-a-number) (incf (gethash 6 h)) :no-error) (error () :type-error))
          (gethash 6 h)))
  (11 22.5 35 36 7 1180591620717411303425 t 5/6 8 :type-error :not-a-number))

(deftest hash-table-fixnum-keys.incf-during-maphash-and-after-remhash
  (let ((h (make-hash-table)) (seen 0))
    (dotimes (i 20) (setf (gethash i h) 0))
    (gethash 3 h)
    (maphash (lambda (k v) (declare (ignore v)) (incf seen) (incf (gethash k h) 100) (incf (gethash (mod (1+ k) 20) h) 1)) h)
    (remhash 5 h)
    (incf (gethash 5 h 0) 7)
    (remhash 6 h)
    (setf (gethash 6 h) 9)
    (incf (gethash 6 h))
    (list seen (hash-table-count h) (gethash 0 h) (gethash 5 h) (gethash 6 h) (gethash 19 h)
          (let ((s 0)) (maphash (lambda (k v) (declare (ignore k)) (incf s v)) h) s)))
  (20 20 101 7 10 101 1835))

(defun alexandria-free-copy (h)
  (let ((c (make-hash-table :test (hash-table-test h) :size (hash-table-size h))))
    (maphash (lambda (k v) (setf (gethash k c) v)) h)
    c))

(deftest hash-table-fixnum-keys.incf-copy-and-independence
  (let* ((h (make-hash-table)) c)
    (dotimes (i 10) (setf (gethash i h) i))
    (gethash 2 h)
    (setq c (alexandria-free-copy h))
    (incf (gethash 3 h) 100) (incf (gethash 3 c) 5) (incf (gethash 4 c) 6)
    (list (gethash 3 h) (gethash 3 c) (gethash 4 h) (gethash 4 c) (hash-table-count c)))
  (103 8 4 10 10))
(defun sb-ext-free-incf (h k) (incf (gethash k h 0)))

(deftest hash-table-fixnum-keys.incf-threads
  (let* ((shared (make-hash-table :synchronized t))
         (ths (loop for k below 8
                    collect (let ((k k))
                              (dotcl-thread:make-thread
                               (lambda ()
                                 (let ((own (make-hash-table)) (ok t))
                                   (dotimes (i 100) (setf (gethash i own) 0))
                                   (gethash 1 own)
                                   (dotimes (i 2000)
                                     (incf (gethash (mod i 100) own 0))
                                     (sb-ext-free-incf shared (mod i 10)))
                                   (dotimes (i 100) (unless (= (gethash i own) 20) (setq ok nil)))
                                   ok))))))
         (results (mapcar #'dotcl-thread:thread-join ths)))
    (list results (loop for i below 10 collect (gethash i shared))))
  ((t t t t t t t t) (1600 1600 1600 1600 1600 1600 1600 1600 1600 1600)))

;; Which tables take the in-place path: strong tables with the fixnum index, existing fixnum keys only
(defun %hk-in-place () (dotnet:static "DotCL.LispHashTable" "GetFixnumIncfInPlace"))
(deftest-compiled-only hash-table-fixnum-keys.incf-in-place-taken
  (flet ((count-for (&rest args)
           (let ((h (apply #'make-hash-table args)) (n0 (%hk-in-place)))
             (dotimes (i 10) (setf (gethash i h) 0))
             (gethash 1 h)
             (dotimes (i 100) (incf (gethash (mod i 10) h 0)))
             (- (%hk-in-place) n0))))
    (list (count-for) (count-for :test 'equal) (count-for :synchronized t)
          (count-for :weakness :key) (count-for :weakness :value)
          (let ((h (make-hash-table)) (n0 (%hk-in-place)))   ; absent keys and non-fixnum keys: the general path
            (dotimes (i 10) (incf (gethash i h 0)) (incf (gethash (list i) h 0)) (incf (gethash (float i) h 0)))
            (- (%hk-in-place) n0))))
  (100 100 100 0 0 0))
