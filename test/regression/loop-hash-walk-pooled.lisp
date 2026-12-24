;;; LOOP over the keys or values of a hash table steps the same pooled walk MAPHASH takes, instead of copying
;;; the entries into a fresh vector first. Results, early exits, nesting and changes made by the body stay the same.

(setf dotcl:*save-sil* t)

(defun %lhw-table (n)
  (let ((h (make-hash-table :test 'equal)))
    (dotimes (i n h) (setf (gethash (format nil "k~D" i) h) i))))

(defun %lhw-keys (h) (loop for k being the hash-keys of h collect k))
(defun %lhw-sum (h) (loop for v being the hash-values of h using (hash-key k) sum (+ v (length k))))
(defun %lhw-find (h key) (loop for k being the hash-keys of h thereis (and (equal k key) k)))
(defun %lhw-nested (h)
  (loop for a being the hash-values of h
        sum (loop for b being the hash-values of h count (< a b))))
(defun %lhw-remove-all (h)
  (loop for k being the hash-keys of h do (remhash k h))
  (hash-table-count h))
(defun %lhw-add-while (h)
  (let ((n 0))
    (loop for k being the hash-keys of h
          do (incf n) (when (< n 3) (setf (gethash (list n) h) n)))
    (>= n 3)))
(defun %lhw-thrower (h)
  (handler-case (loop for k being the hash-keys of h do (error "stop"))
    (error () :caught)))

(defun %lhw-sil-has (fn text)
  (and (search text (%flat-text (dotcl:function-sil fn))) t))

(deftest loop-hash-walk-pooled.values
  (let ((h (%lhw-table 20)))
    (list (length (%lhw-keys h))
          (equal (sort (copy-list (%lhw-keys h)) #'string<) (sort (loop for i below 20 collect (format nil "k~D" i)) #'string<))
          (%lhw-sum h)
          (%lhw-find h "k7") (%lhw-find h "nope")
          (%lhw-nested h)
          (%lhw-keys (make-hash-table))
          (%lhw-remove-all (%lhw-table 10))
          (%lhw-add-while (%lhw-table 5))
          (%lhw-thrower h) (%lhw-thrower h)
          (length (%lhw-keys h))))
  (20 t 240 "k7" nil 190 nil 0 t :caught :caught 20))

(deftest-compiled-only loop-hash-walk-pooled.sil
  (list (%lhw-sil-has #'%lhw-keys "HashTableFlat")
        (%lhw-sil-has #'%lhw-keys "HashWalkBegin")
        (%lhw-sil-has #'%lhw-sum "HashTableFlat"))
  (nil t nil))

(setf dotcl:*save-sil* nil)
