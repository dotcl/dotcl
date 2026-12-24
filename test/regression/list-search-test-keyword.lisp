;;; MEMBER, ASSOC, ADJOIN, RASSOC with the one keyword pair (:test #'equal), (:test #'eql) or (:test #'eq) are
;;; answered from prebuilt records: no keyword names compared, nothing parsed (member :test #'equal on a 4-element
;;; list of strings 75 -> 49 ns). Same answers as before for every test, shape and element type; EQUAL on two
;;; strings checks the characters before EQL.

(defun %lk-parses () (dotnet:static "DotCL.Runtime" "GetListKwParses"))

(defvar *lk-strs* (list "alpha" "beta" "gamma" "delta"))
(defvar *lk-al* (list (cons "alpha" 1) (cons "b" 2) nil (cons "delta" 4)))
(defun %lk-run (n)
  (let ((r 0))
    (dotimes (i n)
      (when (member "delta" *lk-strs* :test #'equal) (incf r))
      (when (assoc "delta" *lk-al* :test #'equal) (incf r))
      (when (member 'x '(a b x) :test #'eq) (incf r))
      (when (assoc 2.5 '((1 . a) (2.5 . b)) :test #'eql) (incf r))
      (when (rassoc "b" '((1 . "a") (2 . "b")) :test #'equal) (incf r)))
    r))

(deftest-compiled-only list-search-test-keyword.no-parse
  (let ((p0 (%lk-parses)))
    (%lk-run 1000)
    (- (%lk-parses) p0))
  0)

(deftest-compiled-only list-search-test-keyword.other-shapes-still-parse
  (let ((p0 (%lk-parses)))
    (member "delta" *lk-strs* :test #'string-equal)
    (member 4 '((1) (4)) :key #'car)
    (assoc "x" *lk-al* :test #'equal :key #'identity)
    (member "delta" *lk-strs* :test 'equal)
    (> (- (%lk-parses) p0) 3))
  t)

(deftest list-search-test-keyword.answers
  (list (member "delta" *lk-strs* :test #'equal)
        (member "zeta" *lk-strs* :test #'equal)
        (member "delta" *lk-strs* :test #'eq)
        (member "delta" *lk-strs* :test #'eql)
        (member '(1 "a") '((0) (1 "a") (2)) :test #'equal)
        (member 2.0 '(1 2.0 3) :test #'eql)
        (member 2.0 '(1 2.0 3) :test #'equal)
        (member 2 '(1 2.0 3) :test #'equal)
        (member #\a '(#\b #\a) :test #'eq)
        (assoc "delta" *lk-al* :test #'equal)
        (assoc "nope" *lk-al* :test #'equal)
        (assoc '(1) '(((0) . a) ((1) . b)) :test #'equal)
        (assoc 'b '((a . 1) (b . 2)) :test #'eq)
        (assoc 1.5 '((1.5 . x)) :test #'eql)
        (rassoc "b" '((1 . "a") (2 . "b")) :test #'equal)
        (adjoin "a" '("a" "b") :test #'equal)
        (adjoin "c" '("a" "b") :test #'equal)
        (let ((l (list "a"))) (pushnew "a" l :test #'equal) (pushnew "b" l :test #'equal) l)
        (member "A" '("a") :test #'equalp)
        (member "a" '("a") :test-not #'equal)
        (member 1 '(2 1) :test (function eql) :key #'identity)
        (handler-case (member 1 '(1 . 2) :test #'equal) (error () :improper))
        (handler-case (assoc 1 '(1) :test #'equal) (error () :bad-entry)))
  (("delta") nil nil nil ((1 "a") (2)) (2.0 3) (2.0 3) nil (#\a) ("delta" . 4) nil ((1) . b) (b . 2) (1.5 . x)
   (2 . "b") ("a" "b") ("c" "a" "b") ("b" "a") ("a") nil (1) (1 . 2) :bad-entry))

;; EQUAL on strings: same object, equal contents, different lengths, case, other string kinds
(deftest list-search-test-keyword.equal-strings
  (let ((s (copy-seq "abc")))
    (list (equal s s) (equal "abc" "abc") (equal "abc" "abd") (equal "abc" "ab") (equal "abc" "ABC")
          (equal "" "") (equal "abc" 'abc)
          (equal (make-array 3 :element-type 'character :initial-element #\a) "aaa")
          (equal (make-array 3 :element-type 'character :initial-element #\a :adjustable t) "aaa")
          (equal "abc" (vector #\a #\b #\c))
          (equal (list "a" "b") (list "a" "b"))
          (equal (cons "a" "b") (cons "a" "c"))
          (equal (coerce "abc" 'base-string) "abc")))
  (t t nil nil nil t nil t t nil t nil t))
