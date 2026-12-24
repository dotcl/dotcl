;;; MAPHASH over an ordinary hash table calls the function directly (no per-entry delegate), and
;;; keeps the walk's rules: entries removed during the walk are not visited, nested walks and
;;; non-local exits leave the table usable.

(defun %mdw-map (f h) (maphash f h))
(defun %mdw-hits () (dotnet:static "DotCL.LispHashTable" "DirectWalkHits"))

(defun %mdw-table (n &key (test 'eql))
  (let ((h (make-hash-table :test test)))
    (dotimes (i n) (setf (gethash i h) (* i i)))
    h))

(deftest maphash-direct-walk.counter-and-values
  (let* ((h (%mdw-table 10)) (sum 0) (h0 (%mdw-hits)))
    (%mdw-map (lambda (k v) (incf sum (+ k v))) h)
    (list (- (%mdw-hits) h0) sum))
  (1 330))

(deftest maphash-direct-walk.equal-table-and-empty
  (let ((h (%mdw-table 5 :test 'equal)) (e (make-hash-table)) (n 0))
    (%mdw-map (lambda (k v) (declare (ignore k v)) (incf n)) h)
    (%mdw-map (lambda (k v) (declare (ignore k v)) (incf n 100)) e)
    n)
  5)

(deftest maphash-direct-walk.removal-during-walk
  (let* ((h (%mdw-table 10)) (seen '()))
    (%mdw-map (lambda (k v) (declare (ignore v))
               (push k seen)
               (when (= k 0) (loop for j from 1 to 9 when (oddp j) do (remhash j h))))
             h)
    (list (length seen) (hash-table-count h) (loop for j from 0 to 9 count (member j seen))))
  (5 5 5))

(deftest maphash-direct-walk.insertion-and-clrhash
  (let* ((h (%mdw-table 3)) (n 0) (m 0) (g (%mdw-table 4)))
    (%mdw-map (lambda (k v) (declare (ignore v)) (incf n) (when (< k 3) (setf (gethash (+ 100 k) h) 1))) h)
    (%mdw-map (lambda (k v) (declare (ignore k v)) (incf m) (clrhash g)) g)
    (list n m (hash-table-count g) (hash-table-count h)))
  (3 1 0 6))

(deftest maphash-direct-walk.nested-and-exit
  (let* ((h (%mdw-table 4)) (pairs 0))
    (%mdw-map (lambda (k1 v1) (declare (ignore k1 v1))
               (%mdw-map (lambda (k2 v2) (declare (ignore k2 v2)) (incf pairs)) h))
             h)
    (let ((r (block out (%mdw-map (lambda (k v) (declare (ignore v)) (when (= k 2) (return-from out :left))) h) :done))
          (n 0))
      (%mdw-map (lambda (k v) (declare (ignore k v)) (incf n)) h)
      (list pairs r n)))
  (16 :left 4))

(deftest maphash-direct-walk.other-tables-still-walk
  (let ((s (make-hash-table :synchronized t)) (w (make-hash-table :weakness :key)) (ns 0) (nw 0)
        (keep (list 1 2 3)))
    (dotimes (i 3) (setf (gethash i s) i))
    (dolist (k keep) (setf (gethash k w) k))
    (let ((h0 (%mdw-hits)))
      (%mdw-map (lambda (k v) (declare (ignore k v)) (incf ns)) s)
      (%mdw-map (lambda (k v) (declare (ignore k v)) (incf nw)) w)
      (list ns nw (- (%mdw-hits) h0))))
  (3 3 0))
