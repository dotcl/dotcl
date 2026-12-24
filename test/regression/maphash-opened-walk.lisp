;;; MAPHASH with a literal lambda opens into a walk of a snapshot of the entries. The step of the
;;; walk is a branch on a bool (no T / NIL made and tested), and the key and value of an entry
;;; are read from the snapshot until the table has been changed.

(defun %mow-fill (n &rest args)
  (let ((h (apply #'make-hash-table args)))
    (dotimes (i n) (setf (gethash i h) (* i 10)))
    h))

(defun %mow-pairs (h)
  (let ((r nil)) (maphash (lambda (k v) (push (cons k v) r)) h) (sort r #'< :key #'car)))

(deftest maphash-opened-walk.all-entries
  (let ((h (%mow-fill 5)))
    (%mow-pairs h))
  ((0 . 0) (1 . 10) (2 . 20) (3 . 30) (4 . 40)))

(deftest maphash-opened-walk.nil-key-and-value
  (let ((h (make-hash-table)))
    (setf (gethash nil h) nil (gethash 1 h) nil)
    (sort (let ((r nil)) (maphash (lambda (k v) (push (list k v) r)) h) r)
          (lambda (a b) (and (null (car a)) (car b)))))
  ((nil nil) (1 nil)))

(deftest maphash-opened-walk.remhash-of-later-entries
  (let ((h (%mow-fill 6)) (seen nil))
    (maphash (lambda (k v) (declare (ignore v))
               (push k seen)
               (dotimes (j 6) (unless (= j k) (remhash j h))))
             h)
    (list (length seen) (hash-table-count h)))
  (1 1))

(deftest maphash-opened-walk.new-entries-are-not-visited
  (let ((h (%mow-fill 3)) (n 0))
    (maphash (lambda (k v) (declare (ignore v)) (incf n) (setf (gethash (+ 100 k) h) 1)) h)
    (list n (hash-table-count h)))
  (3 6))

(deftest maphash-opened-walk.clrhash-ends-the-walk
  (let ((h (%mow-fill 5)) (n 0))
    (maphash (lambda (k v) (declare (ignore k v)) (incf n) (clrhash h)) h)
    n)
  1)

(deftest maphash-opened-walk.return-from
  (let ((h (%mow-fill 5)))
    (block done
      (maphash (lambda (k v) (declare (ignore v)) (when (= k 3) (return-from done :found))) h)
      :none))
  :found)

(deftest maphash-opened-walk.nested
  (let ((h (%mow-fill 3)) (n 0))
    (maphash (lambda (k v) (declare (ignore k v))
               (maphash (lambda (k2 v2) (declare (ignore k2 v2)) (incf n)) h))
             h)
    n)
  9)

(deftest maphash-opened-walk.synchronized-and-weak
  (list (length (%mow-pairs (%mow-fill 4 :synchronized t)))
        (length (%mow-pairs (%mow-fill 4 :weakness :key))))
  (4 4))

;;; The compiled walk branches on the step directly.
(deftest-compiled-only maphash-opened-walk.step-is-a-bool-branch
  (let* ((ct (find-symbol "COMPILE-TOPLEVEL" "DOTCL.CIL-COMPILER"))
         (s (let ((*print-pretty* nil) (*print-length* nil) (*print-level* nil))
              (prin1-to-string
               (funcall ct '(defun %mow-probe (h)
                             (maphash (lambda (k v) (declare (ignore k v)) nil) h)))))))
    (list (and (search "IsTrueHashWalkNext" s) t)
          (not (search "Runtime.HashWalkNext" s))))
  (t t))
