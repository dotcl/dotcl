;;; A hash table made without :REHASH-SIZE / :REHASH-THRESHOLD reports the defaults as the same
;;; two float objects every other such table reports, so MAKE-HASH-TABLE makes no float per table.

(deftest hash-table-default-rehash.values
  (let ((h (make-hash-table :test 'equal)))
    (list (hash-table-rehash-size h) (hash-table-rehash-threshold h)))
  (1.5 1.0))

(deftest hash-table-default-rehash.shared
  (let ((a (make-hash-table)) (b (make-hash-table :test 'equal)))
    (list (eq (hash-table-rehash-size a) (hash-table-rehash-size b))
          (eq (hash-table-rehash-threshold a) (hash-table-rehash-threshold b))))
  (t t))

(deftest hash-table-default-rehash.explicit-kept
  (let ((a (make-hash-table :rehash-size 2.0 :rehash-threshold 0.5)) (b (make-hash-table)))
    (list (hash-table-rehash-size a) (hash-table-rehash-threshold a)
          (hash-table-rehash-size b) (hash-table-rehash-threshold b)))
  (2.0 0.5 1.5 1.0))
