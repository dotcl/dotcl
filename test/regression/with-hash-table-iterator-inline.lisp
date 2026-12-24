;;; WITH-HASH-TABLE-ITERATOR's name is a macro whose call is the step in place, so a
;;; MULTIPLE-VALUE-BIND of it binds the three values from the branches with no values
;;; channel; every other way to call it still gets (values more key value).

(setf dotcl:*save-sil* t)

(defun %hti-table (n)
  (let ((h (make-hash-table)))
    (dotimes (i n h) (setf (gethash i h) (* i i)))))

(defun %hti-bind (h)
  (let ((n 0) (sum 0))
    (with-hash-table-iterator (nx h)
      (loop (multiple-value-bind (more k v) (nx)
              (unless more (return))
              (incf n) (incf sum (+ k v)))))
    (list n sum)))

(defun %hti-sil-count (fn text)
  (let ((s (%flat-text (dotcl:function-sil fn))) (n 0) (p 0))
    (loop (let ((q (search text s :start2 p)))
            (unless q (return n))
            (incf n)
            (setf p (1+ q))))))

(deftest-compiled-only with-hash-table-iterator-inline.emitted
  (list (%hti-sil-count #'%hti-bind "BindNthI") (%hti-sil-count #'%hti-bind "Values3Mode"))
  (0 0))

(deftest with-hash-table-iterator-inline.walk
  (%hti-bind (%hti-table 100))
  (100 333300))

(deftest with-hash-table-iterator-inline.empty
  (%hti-bind (make-hash-table))
  (0 0))

(deftest with-hash-table-iterator-inline.value-forms
  (let ((h (%hti-table 2)))
    (with-hash-table-iterator (nx h)
      (list (multiple-value-list (nx))
            (multiple-value-list (nx))
            (multiple-value-list (nx))
            (multiple-value-list (nx)))))
  ((t 0 0) (t 1 1) (nil) (nil)))

(deftest with-hash-table-iterator-inline.primary-and-closure
  (let ((h (%hti-table 3)) (out '()))
    (with-hash-table-iterator (nx h)
      (let ((f (lambda () (multiple-value-list (nx)))))
        (push (nx) out)
        (push (funcall f) out)
        (push (nx) out)
        (push (nx) out)))
    (list (nth 3 out) (nth 2 out) (nth 1 out) (nth 0 out)))
  (t (t 1 1) t nil))

(deftest with-hash-table-iterator-inline.remhash-during-walk
  (let ((h (%hti-table 20)) (seen 0))
    (with-hash-table-iterator (nx h)
      (loop (multiple-value-bind (more k v) (nx)
              (declare (ignore v))
              (unless more (return))
              (incf seen)
              (remhash k h))))
    (list seen (hash-table-count h)))
  (20 0))

(deftest with-hash-table-iterator-inline.nested-and-shadowed-names
  (let ((a (%hti-table 3)) (b (%hti-table 2)) (pairs 0) (k 100) (v 200) (more 300))
    (with-hash-table-iterator (nx a)
      (loop (multiple-value-bind (m1 k1 v1) (nx)
              (declare (ignore k1 v1))
              (unless m1 (return))
              (with-hash-table-iterator (nx b)
                (loop (multiple-value-bind (m2 k2 v2) (nx)
                        (declare (ignore k2 v2))
                        (unless m2 (return))
                        (incf pairs)))))))
    (list pairs k v more))
  (6 100 200 300))

