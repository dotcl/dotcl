;;; HASH-TABLE-FLAT (the snapshot the hash-table iterators walk; LOOP steps the pooled MAPHASH walk instead)
;;; is built by a bulk copy of the entries, in the order MAPHASH walks them, and leaves the
;;; walk buffer free for the next walk.

(defun %htf-copies () (dotnet:static "DotCL.LispHashTable" "FlatBulkCopies"))

(defun %htf-table (n &key (test 'eql))
  (let ((h (make-hash-table :test test)))
    (dotimes (i n h) (setf (gethash (if (eq test 'equal) (format nil "k~D" i) i) h) (* i 3)))))

(defun %htf-maphash-flat (h)
  (let ((r '())) (maphash (lambda (k v) (push k r) (push v r)) h) (coerce (nreverse r) 'vector)))

(deftest-compiled-only hash-table-flat-bulk.counted
  (let ((h (%htf-table 50)) (c0 (%htf-copies)))
    (hash-table-flat h)
    ;; LOOP steps the pooled walk MAPHASH takes and makes no copy.
    (loop for k being the hash-keys of h count t)
    (list (- (%htf-copies) c0)))
  (1))

(deftest hash-table-flat-bulk.order-and-content
  (loop for n in '(0 1 2 15 16 17 100 1000)
        always (loop for test in '(eql equal)
                     always (let ((h (%htf-table n :test test)))
                              (equalp (hash-table-flat h) (%htf-maphash-flat h)))))
  t)

(deftest hash-table-flat-bulk.nested-walks
  (let ((h (%htf-table 100)) (outer 0) (inner 0))
    (loop for k being the hash-keys of h
          do (incf outer)
             (maphash (lambda (a b) (declare (ignore a b)) (incf inner)) h)
             (hash-table-flat h))
    (list outer inner (length (hash-table-flat h))))
  (100 10000 200))

(deftest hash-table-flat-bulk.mutation-during-loop
  (let ((h (%htf-table 20)) (seen 0))
    (loop for k being the hash-keys of h
          do (incf seen) (remhash k h) (setf (gethash (+ k 1000) h) 1))
    (list seen (hash-table-count h)))
  (20 20))

(deftest hash-table-flat-bulk.weak-and-synchronized
  (let ((w (make-hash-table :weakness :key)) (s (make-hash-table :synchronized t)))
    (dotimes (i 10) (setf (gethash i w) i (gethash i s) i))
    (list (length (hash-table-flat w)) (length (hash-table-flat s))))
  (20 20))
