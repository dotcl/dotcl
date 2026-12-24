;;; An EQUAL hash table looks a key up by its characters: a string with a fill pointer (the buffer a parser
;;; builds a key in) is hashed and compared where its characters are, without a System.String made of it for
;;; each lookup and each comparison. The keys found, the keys that do not match, and EQUAL itself are as before.

(defun %eh-bytes () (dotnet:static "System.GC" "GetAllocatedBytesForCurrentThread"))

(defun eh-fp (s &optional (extra 10))
  (let ((b (make-array (+ (length s) extra) :adjustable t :fill-pointer 0 :element-type 'character)))
    (loop for c across s do (vector-push-extend c b))
    b))

(deftest equal-hash-fill-pointer-strings.lookups
  (let ((h (make-hash-table :test 'equal)))
    (setf (gethash "alpha" h) 1 (gethash "beta" h) 2 (gethash (eh-fp "gamma") h) 3 (gethash "" h) 0)
    (list (gethash (eh-fp "alpha") h) (gethash "beta" h) (gethash "gamma" h) (gethash (eh-fp "gamma" 0) h)
          (gethash (eh-fp "") h) (gethash (eh-fp "alph") h) (gethash (eh-fp "alphab") h) (gethash (eh-fp "ALPHA") h)
          (gethash (copy-seq "alpha") h) (gethash (coerce "beta" 'simple-base-string) h) (gethash 'alpha h)
          (gethash (list "alpha") h) (hash-table-count h)))
  (1 2 3 3 0 nil nil nil 1 2 nil nil 4))

(deftest equal-hash-fill-pointer-strings.fill-pointer-and-displaced
  (let ((h (make-hash-table :test 'equal))
        (b (make-array 10 :adjustable t :fill-pointer 0 :element-type 'character)))
    (loop for c across "abcdef" do (vector-push-extend c b))
    (setf (fill-pointer b) 3)
    (setf (gethash "abc" h) :abc)
    (list (gethash b h)
          (progn (setf (fill-pointer b) 6) (gethash b h))
          (progn (setf (fill-pointer b) 3) (gethash (make-array 3 :element-type 'character :displaced-to b) h))
          (gethash (make-array 2 :element-type 'character :displaced-to "xabcx" :displaced-index-offset 1) h)
          (gethash (make-array 3 :element-type 'character :displaced-to "xabcx" :displaced-index-offset 1) h)))
  (:abc nil :abc nil :abc))

(deftest equal-hash-fill-pointer-strings.equal-itself
  (list (equal (eh-fp "abc") "abc") (equal "abc" (eh-fp "abc")) (equal (eh-fp "abc") (eh-fp "abc"))
        (equal (eh-fp "abc") "abd") (equal (eh-fp "abc") "abcd") (equal (eh-fp "abc" 0) (eh-fp "abc" 5))
        (equal (list "a" (eh-fp "b")) (list "a" "b")) (equalp (eh-fp "AbC") "aBc")
        (equal (eh-fp "x") 'x) (equal (eh-fp "x") (vector #\x)))
  (t t t nil nil t t t nil nil))

(deftest equal-hash-fill-pointer-strings.other-tests
  (let ((e (make-hash-table :test 'equalp)) (l (make-hash-table :test 'eql)) (q (make-hash-table :test 'eq)))
    (setf (gethash "Key" e) 1 (gethash "key" l) 2)
    (let ((k (eh-fp "key")))
      (setf (gethash k q) 3)
      (list (gethash (eh-fp "kEY") e) (gethash k l) (gethash (eh-fp "key") q) (gethash k q) (gethash "key" l))))
  (1 nil nil 3 nil))

(deftest equal-hash-fill-pointer-strings.threads
  (let ((h (make-hash-table :test 'equal :synchronized t)))
    (setf (gethash "key57" h) 57)
    (let ((ts (loop repeat 4 collect (dotcl:make-thread (lambda () (let ((n 0)) (dotimes (i 2000) (incf n (gethash (eh-fp "key57") h 0))) n))))))
      (mapcar #'dotcl-internal::%thread-join ts)))
  (114000 114000 114000 114000))

;; a lookup with a fill-pointer key makes no copy of its characters
(deftest-compiled-only equal-hash-fill-pointer-strings.allocates-nothing
  (let ((h (make-hash-table :test 'equal)) (k (eh-fp "a-key-of-some-length-12345")))
    (setf (gethash (copy-seq "a-key-of-some-length-12345") h) 1)
    (dotimes (i 100) (gethash k h))
    (< (min-allocated-bytes-logged (lambda () (dotimes (i 1000) (gethash k h)))) 2000))
  t)
