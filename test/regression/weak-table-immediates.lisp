;;; An entry of a weak hash table whose key (:weakness :key) or value (:weakness :value) is a fixnum, a character or a single
;;; float stays after a collection: those are not objects that a collection can reclaim (SBCL keeps them too). A table
;;; that holds only such entries keeps all of them; one that holds fresh strings keeps no more than it was given.

(defun %wti-fill (h n)
  (dotimes (i n) (setf (gethash (+ 100000 (* i 7)) h) (+ 1000000 (* i i)))))

(deftest weak-table-immediates.value-side
  (let ((h (make-hash-table :weakness :value)))
    (%wti-fill h 2000)
    (dotcl:gc) (dotcl:gc)
    (list (hash-table-count h) (gethash 100000 h) (gethash (+ 100000 (* 1999 7)) h)))
  (2000 1000000 4996001))

(deftest weak-table-immediates.key-side
  (let ((h (make-hash-table :weakness :key)))
    (%wti-fill h 2000)
    (dotcl:gc) (dotcl:gc)
    (list (hash-table-count h) (gethash (+ 100000 (* 7 5)) h)))
  (2000 1000025))

(deftest weak-table-immediates.chars-and-singles
  (let ((h (make-hash-table :weakness :key-and-value :test 'eql)))
    (dotimes (i 300) (setf (gethash (code-char (+ 200 i)) h) (float (+ 1000 i) 1f0)))
    (dotcl:gc) (dotcl:gc)
    (list (hash-table-count h) (gethash (code-char 205) h)))
  (300 1005.0))
