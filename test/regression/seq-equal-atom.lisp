;;; FIND, POSITION, COUNT, REMOVE and SUBSTITUTE with :TEST #'EQUAL and a fixnum, character or symbol item
;;; compare as EQL does (EQUAL is EQL on those); bignums, floats, ratios, complexes, conses, strings and
;;; bit vectors keep EQUAL, and :KEY, :TEST-NOT and other test functions do not take the shortcut.

(defun sea-hits () (dotnet:static "DotCL.Runtime" "SeqEqualAtomHits"))

(defmacro sea (form)
  `(let ((h0 (sea-hits))) (list ,form (- (sea-hits) h0))))

(deftest equal-atom.fixnums-chars-symbols
  (let ((l (list 1 2 3 2 1)) (v (vector #\a #\b #\a)) (s (list 'x nil t 'y nil)))
    (list (sea (position 2 l :test #'equal)) (sea (find 3 l :test #'equal)) (sea (count 1 l :test #'equal))
          (sea (position 2 l :test #'equal :from-end t)) (sea (position 2 l :test #'equal :start 2))
          (sea (count 1 l :test #'equal :start 1 :end 4))
          (sea (position #\a v :test #'equal)) (sea (count #\a v :test #'equal)) (sea (find #\z v :test #'equal))
          (sea (position nil s :test #'equal)) (sea (position t s :test #'equal)) (sea (count 'x s :test #'equal))
          (sea (position 9 l :test #'equal))))
  ((1 1) (3 1) (2 1) (3 1) (3 1) (0 1) (0 1) (2 1) (nil 1) (1 1) (2 1) (1 1) (nil 1)))

(deftest equal-atom.results-of-remove-and-substitute
  (list (remove 2 (list 1 2 3 2) :test #'equal) (coerce (remove #\a (vector #\a #\b) :test #'equal) 'list)
        (substitute 0 2 (list 1 2 3 2) :test #'equal) (substitute 'q 'p (list 'p 'r 'p) :test #'equal)
        (remove 2 (list 1 2 3 2) :test #'equal :count 1 :from-end t)
        (remove 'x (list 'x nil 'y) :test #'equal)
        (remove nil (list 1 nil 2 nil) :test #'equal))
  ((1 3) (#\b) (1 0 3 0) (q r q) (1 2 3) (nil y) (1 2)))

(deftest equal-atom.other-items-keep-equal
  (let ((h0 (sea-hits)))
    (list (position "ab" (list "x" "ab") :test #'equal)
          (position (list 1 2) (list 3 (list 1 2)) :test #'equal)
          (position (expt 10 30) (list 1 (expt 10 30)) :test #'equal)
          (position 1.5d0 (list 1.0d0 1.5d0) :test #'equal)
          (position 1/2 (list 1/3 1/2) :test #'equal)
          (position #c(1 2) (list 1 #c(1 2)) :test #'equal)
          (position #*101 (list #*0 #*101) :test #'equal)
          (position 1 (list 1.0 1) :test #'equal)
          (- (sea-hits) h0)))
  (1 1 1 1 1 1 1 1 1))

(deftest equal-atom.key-test-not-and-other-tests-keep-their-path
  (let ((h0 (sea-hits)) (calls 0))
    (list (position 2 (list 1 2 3) :test #'equal :key #'1-)
          (position 2 (list 1 2 3) :test-not #'equal)
          (position 2 (list 1 2.0 2) :test #'=)
          (position 2 (list 1 2 3) :test (lambda (a b) (incf calls) (equal a b)))
          calls
          (- (sea-hits) h0)))
  (2 0 1 1 2 0))

(deftest equal-atom.empty-and-bad-arguments
  (list (position 1 nil :test #'equal) (position 1 #() :test #'equal) (count 1 "" :test #'equal)
        (handler-case (position 1 5 :test #'equal) (type-error () :type-error))
        (handler-case (position 1 (list 1 2) :test #'equal :start 3) (error () :error)))
  (nil nil 0 :type-error :error))
