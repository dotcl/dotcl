;;; EQUAL and EQUALP hash of dotted cons keys must include the cdr tail.

(deftest equal-hash-cons-tail.dotted-keys
  (let ((h (make-hash-table :test 'equal)))
    (dotimes (i 20)
      (setf (gethash (cons 7 i) h) i))
    (setf (gethash (cons 1 (cons 2 3)) h) :nested-a
          (gethash (cons 1 (cons 2 4)) h) :nested-b)
    (list (hash-table-count h)
          (gethash (cons 7 13) h)
          (gethash (cons 7 20) h)
          (gethash (cons 8 13) h)
          (gethash (cons 1 (cons 2 3)) h)
          (gethash (cons 1 (cons 2 4)) h)))
  (22 13 nil nil :nested-a :nested-b))

(deftest equal-hash-cons-tail.equalp-dotted-keys
  (let ((h (make-hash-table :test 'equalp)))
    (dotimes (i 20)
      (setf (gethash (cons 7 i) h) i))
    (list (hash-table-count h)
          (gethash (cons 7 13) h)
          (gethash (cons 7 20) h)
          (gethash (cons 7 13.0d0) h)))
  (20 13 nil 13))

(defun %ehc-equal-tests () (dotnet:static "DotCL.LispHashTable" "GetEqualTestCalls"))
(defun %ehc-equalp-tests () (dotnet:static "DotCL.LispHashTable" "GetEqualpTestCalls"))

(deftest-compiled-only equal-hash-cons-tail.no-bucket-collapse
  (let ((h (make-hash-table :test 'equal))
        (n 400))
    (dotimes (i n)
      (setf (gethash (cons 7 i) h) i))
    (let ((e0 (%ehc-equal-tests))
          (sum 0))
      (dotimes (i n)
        (incf sum (gethash (cons 7 i) h -1)))
      (list sum (< (- (%ehc-equal-tests) e0) (* n 4)))))
  (79800 t))

(deftest-compiled-only equal-hash-cons-tail.equalp-no-bucket-collapse
  (let ((h (make-hash-table :test 'equalp))
        (n 400))
    (dotimes (i n)
      (setf (gethash (cons 7 i) h) i))
    (let ((e0 (%ehc-equalp-tests))
          (sum 0))
      (dotimes (i n)
        (incf sum (gethash (cons 7 i) h -1)))
      (list sum (< (- (%ehc-equalp-tests) e0) (* n 4)))))
  (79800 t))

;;; Tails that are not NIL: the lookup answers are the EQUAL / EQUALP answers.
(deftest equal-hash-cons-tail.atom-tails
  (let ((e (make-hash-table :test 'equal))
        (p (make-hash-table :test 'equalp)))
    (setf (gethash (cons 1 "ab") e) :str
          (gethash (cons 1 2.5d0) e) :dbl
          (gethash (cons 1 #\x) e) :chr
          (gethash (cons 1 'sym) e) :sym
          (gethash (list* 1 2 3 4 5 6 7 8 9 10 11 "tail") e) :long
          (gethash (cons 1 "ab") p) :str
          (gethash (cons 1 2) p) :int
          (gethash (list* 1 2 3 4 5 6 7 8 9 10 11 "tail") p) :long)
    (list (gethash (cons 1 (copy-seq "ab")) e)
          (gethash (cons 1 2.5d0) e)
          (gethash (cons 1 2.5f0) e)
          (gethash (cons 1 #\x) e)
          (gethash (cons 1 'sym) e)
          (gethash (list* 1 2 3 4 5 6 7 8 9 10 11 (copy-seq "tail")) e)
          (gethash (list* 1 2 3 4 5 6 7 8 9 10 11 "tails") e)
          (gethash (cons 1 "AB") e)
          (gethash (cons 1 "AB") p)
          (gethash (cons 1 2.0d0) p)
          (gethash (cons 1 2) p)
          (gethash (list* 1 2 3 4 5 6 7 8 9 10 11 "TAIL") p)
          (gethash (list 1 2 3 4 5 6 7 8 9 10 11) p)))
  (:str :dbl nil :chr :sym :long nil nil :str :int :int :long nil))
