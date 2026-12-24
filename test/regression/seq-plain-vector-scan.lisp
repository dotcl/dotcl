;;; FIND, POSITION and COUNT on a plain simple-vector read the elements array directly. The answers for
;;; every keyword shape, for vectors holding NIL slots, fill-pointer vectors and displaced vectors stay as
;;; they were; a displaced or numeric vector does not take the direct scan.

(defun spv-hits () (dotnet:static "DotCL.Runtime" "PlainScanHits"))

(defmacro spv-counted (form)
  `(let ((h0 (spv-hits))) (list ,form (- (spv-hits) h0))))

(deftest plain-scan.find-position-count
  (let ((v (vector 5 3 9 3 7 3 1)))
    (list (spv-counted (find 3 v)) (spv-counted (position 3 v)) (spv-counted (count 3 v))
          (spv-counted (find 3 v :from-end t)) (spv-counted (position 3 v :from-end t))
          (spv-counted (position 3 v :start 2)) (spv-counted (position 3 v :start 2 :end 3))
          (spv-counted (count 3 v :start 2 :end 6)) (spv-counted (find 4 v)) (spv-counted (position 4 v))
          (spv-counted (count 4 v))))
  ((3 1) (1 1) (3 1) (3 1) (5 1) (3 1) (nil 1) (2 1) (nil 1) (nil 1) (0 1)))

(deftest plain-scan.empty-one-and-edges
  (list (spv-counted (find 1 #())) (spv-counted (position 1 #())) (spv-counted (count 1 #()))
        (spv-counted (find 1 #(1))) (spv-counted (position 1 #(1))) (spv-counted (count 1 #(1)))
        (spv-counted (position 1 #(0 0 1) :start 3)) (spv-counted (count 1 #(1 1 1) :end 0)))
  ((nil 1) (nil 1) (0 1) (1 1) (0 1) (1 1) (nil 1) (0 1)))

(deftest plain-scan.keywords
  (let ((v (vector 1 2 3 2 1)) (c (vector '(a . 1) '(b . 2) '(a . 3))))
    (list (spv-counted (find 2 v :key #'1-)) (spv-counted (position 2 v :key #'1+))
          (spv-counted (count 2 v :test #'<)) (spv-counted (count 2 v :test-not #'eql))
          (spv-counted (position 'a c :key #'car :from-end t)) (spv-counted (find 'b c :key #'car))
          (spv-counted (position 2.0 (vector 1 2 3) :test #'=)) (spv-counted (position 2 (vector 1.0 2.0) :test #'=))
          (spv-counted (position 2 (vector 1.0 2.0))) (spv-counted (find 2.0 (vector 1 2.0)))))
  ((3 1) (0 1) (1 1) (3 1) (2 1) ((b . 2) 1) (1 1) (1 1) (nil 1) (2.0 1)))

(deftest plain-scan.items-of-other-types
  (let ((s (vector "ab" #\c 'x nil t 1.5d0 (expt 10 30) 2/3 (list 1))))
    (list (position "ab" s :test #'equal) (position #\c s) (position 'x s) (position nil s) (position t s)
          (position 1.5d0 s) (position (expt 10 30) s) (position 2/3 s) (position '(1) s :test #'equal)
          (position "ab" s) (count nil s)))
  (0 1 2 3 4 5 6 7 8 nil 1))

(deftest plain-scan.unset-slots-and-fill-pointers
  (let ((a (make-array 4)) (f (make-array 6 :fill-pointer 3 :adjustable t :initial-element 7)))
    (setf (aref a 2) 5)
    (list (position nil a) (count nil a) (find 5 a) (count 7 f) (position 7 f :from-end t)
          (progn (setf (fill-pointer f) 6) (count 7 f))))
  (0 3 5 3 2 6))

(deftest plain-scan.displaced-and-numeric-do-not-take-it
  (let* ((base (vector 1 2 3 4 5)) (d (make-array 3 :displaced-to base :displaced-index-offset 1))
         (n (make-array 4 :element-type '(unsigned-byte 8) :initial-contents '(4 5 6 5))))
    (list (spv-counted (position 3 d)) (spv-counted (count 4 d)) (spv-counted (position 5 n))
          (spv-counted (find 9 n)) (spv-counted (position #\a "banana")) (spv-counted (position 3 (list 1 2 3)))))
  ((1 0) (1 0) (1 0) (nil 0) (1 0) (2 0)))

(deftest plain-scan.errors-keep-their-kind
  (let ((v (vector 1 2 3)))
    (list (handler-case (position 1 v :start 4) (error () :error))
          (handler-case (find 1 v :end 9) (error () :error))
          (handler-case (count 1 v :start 2 :end 1) (error () :error))))
  (:error :error :error))

;;; The order :KEY and :TEST are called in, which :FROM-END reverses and :START / :END bound.
(defun spv-order (fn &rest keys)
  (let ((seen nil))
    (apply fn 99 (vector 1 2 3 4 5) :key (lambda (x) (push x seen) x) keys)
    (nreverse seen)))

(deftest plain-scan.key-call-order
  (list (spv-order #'count) (spv-order #'count :from-end t)
        (spv-order #'find) (spv-order #'find :from-end t)
        (spv-order #'position) (spv-order #'position :from-end t)
        (spv-order #'count :from-end t :start 1 :end 4) (spv-order #'position :start 2)
        (let ((c 0))
          (count 1 #(1 2 3 7 4 5 7 6 2 8) :from-end t :key (lambda (x) (prog1 (- x c) (incf c))))))
  ((1 2 3 4 5) (5 4 3 2 1) (1 2 3 4 5) (5 4 3 2 1) (1 2 3 4 5) (5 4 3 2 1) (4 3 2) (3 4 5) 3))

(deftest plain-scan.test-call-order
  (let ((seen nil))
    (count 9 (vector 1 2 3) :from-end t :test (lambda (a b) (push (list a b) seen) nil))
    (list (reverse seen)
          (let ((seen2 nil))
            (count 9 (vector 1 2 3) :test (lambda (a b) (push (list a b) seen2) nil))
            (reverse seen2))))
  (((9 3) (9 2) (9 1)) ((9 1) (9 2) (9 3))))
