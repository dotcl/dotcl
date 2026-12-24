;;; (MEMBER item list :test #'EQUAL) is a direct call; for a character, a fixnum or a symbol (where EQUAL
;;; is EQL) it searches like the default test. Strings, conses, bit vectors, floats, bignums, ratios and
;;; any call with :KEY or :TEST-NOT keep EQUAL. The counter tests need an emitting build.

(defun mea-hits () (dotnet:static "DotCL.Runtime" "MemberEqualAtomHits"))

(defmacro mea (item list)
  `(let* ((h0 (mea-hits)) (r (member ,item ,list :test #'equal)))
     (list (if r (length r) nil) (- (mea-hits) h0))))

(deftest-emitting-only member-equal-atom.chars
  (let ((ws (list #\space #\newline #\return #\tab)))
    (list (mea #\space ws) (mea #\tab ws) (mea #\a ws) (mea #\a nil)
          (mea #\a (list "a" #\a)) (mea #\A (list #\a))))
  ((4 1) (1 1) (nil 1) (nil 1) (1 1) (nil 1)))

(deftest-emitting-only member-equal-atom.fixnums-and-symbols
  (list (mea 0 (list 1 2 0 3)) (mea most-positive-fixnum (list 1 most-positive-fixnum))
        (mea -1 (list 1 -1)) (mea :b (list :a :b :c)) (mea 'x (list 'y 'x))
        (mea nil (list 1 nil 2)) (mea t (list nil t)) (mea :a (list "A" 'a)) (mea 1 (list 1.0 1)))
  ((2 1) (1 1) (1 1) (2 1) (1 1) (2 1) (1 1) (nil 1) (1 1)))

(deftest member-equal-atom.other-items-keep-equal
  (list (mea "ab" (list "x" "ab" "y")) (mea (list 1 2) (list 3 (list 1 2) 4))
        (mea #*101 (list #*0 #*101)) (mea 1.5 (list 2.5 1.5)) (mea (expt 10 30) (list 1 (expt 10 30)))
        (mea 1/2 (list 1/3 1/2)) (mea "ab" nil))
  ((2 0) (2 0) (1 0) (1 0) (1 0) (1 0) (nil 0)))

(deftest member-equal-atom.key-and-test-not-keep-equal
  (let ((h0 (mea-hits)))
    (list (length (member 2 (list 1 2 3) :test #'equal :key #'1+))
          (length (member 2 (list 1 2 3) :test-not #'equal))
          (- (mea-hits) h0)))
  (3 3 0))

(deftest member-equal-atom.improper-and-multiple-values
  (list (handler-case (member #\a 5 :test #'equal) (type-error () :type-error))
        (handler-case (member "a" 5 :test #'equal) (type-error () :type-error))
        (multiple-value-list (member #\b (list #\a #\b) :test #'equal))
        (multiple-value-list (member "b" (list "a" "b") :test #'equal)))
  (:type-error :type-error ((#\b)) (("b"))))

;;; The answers without the counter, which an emit-free build does not move.
(deftest member-equal-atom.answers-in-every-build
  (list (length (member #\tab (list #\space #\newline #\return #\tab) :test #'equal))
        (member #\a (list #\b) :test #'equal)
        (length (member 0 (list 1 2 0 3) :test #'equal))
        (length (member :b (list :a :b :c) :test #'equal))
        (length (member nil (list 1 nil 2) :test #'equal))
        (length (member "ab" (list "x" "ab") :test #'equal)))
  (1 nil 2 2 2 1))
