;;; :TEST #'STRING= on the list and sequence functions (ASSOC, RASSOC, MEMBER, ADJOIN, FIND, POSITION, REMOVE, COUNT ...) compares the
;;; strings directly instead of calling STRING= for every element. The answers are those of the same call with an
;;; equivalent lambda as the test: string designators (symbols, characters), strings with a fill pointer, :KEY, :TEST-NOT,
;;; :FROM-END and the errors for a thing that is not a string designator.

(defun %sel-hits () (dotnet:static "DotCL.Runtime" "StringEqListTestHits"))
(defun %sel-eq (a b) (string= a b))

(defvar *sel-alist* (list (cons "alpha" 1) (cons "Beta" 2) (cons 'gamma 3) (cons #\d 4) (cons "alpha" 5) nil (cons "" 6)))
(defvar *sel-list* (list "one" "Two" 'three #\f "one" ""))

(deftest string-eq-list-test.same-as-lambda
  (let ((items (list "alpha" "ALPHA" "beta" "Beta" "gamma" 'gamma "GAMMA" "d" #\d "" "al" "alphaa" 'beta)))
    (list
     (loop for it in items always (equal (assoc it *sel-alist* :test #'string=) (assoc it *sel-alist* :test #'%sel-eq)))
     (loop for it in items always (equal (rassoc it (mapcar (lambda (c) (and c (cons (cdr c) (car c)))) *sel-alist*) :test #'string=)
                                          (rassoc it (mapcar (lambda (c) (and c (cons (cdr c) (car c)))) *sel-alist*) :test #'%sel-eq)))
     (loop for it in items always (equal (member it *sel-list* :test #'string=) (member it *sel-list* :test #'%sel-eq)))
     (loop for it in items always (equal (adjoin it *sel-list* :test #'string=) (adjoin it *sel-list* :test #'%sel-eq)))
     (loop for it in items always (eql (position it *sel-list* :test #'string=) (position it *sel-list* :test #'%sel-eq)))
     (loop for it in items always (eql (position it *sel-list* :test #'string= :from-end t) (position it *sel-list* :test #'%sel-eq :from-end t)))
     (loop for it in items always (equal (find it *sel-list* :test #'string=) (find it *sel-list* :test #'%sel-eq)))
     (loop for it in items always (equal (remove it *sel-list* :test #'string=) (remove it *sel-list* :test #'%sel-eq)))
     (loop for it in items always (eql (count it *sel-list* :test #'string=) (count it *sel-list* :test #'%sel-eq)))
     (loop for it in items always (equal (assoc it *sel-alist* :test #'string= :key (lambda (x) (string-downcase x)))
                                          (assoc it *sel-alist* :test #'%sel-eq :key (lambda (x) (string-downcase x)))))
     (loop for it in items always (equal (member it *sel-list* :test-not #'string=) (member it *sel-list* :test-not #'%sel-eq)))))
  (t t t t t t t t t t t))

(deftest string-eq-list-test.values
  (list (assoc "Beta" *sel-alist* :test #'string=)
        (assoc "gamma" *sel-alist* :test #'string=)
        (assoc "d" *sel-alist* :test #'string=)
        (assoc "zzz" *sel-alist* :test #'string=)
        (member "three" *sel-list* :test #'string=)
        (position "one" *sel-list* :test #'string= :from-end t)
        (count "one" *sel-list* :test #'string=)
        (remove "one" *sel-list* :test #'string=)
        (assoc (make-array 3 :element-type 'character :initial-contents "abc" :fill-pointer 2)
               (list (cons "ab" 7) (cons "abc" 8)) :test #'string=)
        (assoc "x" nil :test #'string=)
        (member "x" nil :test #'string=))
  (("Beta" . 2) nil (#\d . 4) nil nil 4 2 ("Two" THREE #\f "")
   ("ab" . 7) nil nil))

(deftest string-eq-list-test.errors
  (list (handler-case (assoc "a" (list (cons 1 2)) :test #'string=) (type-error () :type-error))
        (handler-case (member 5 (list "a") :test #'string=) (type-error () :type-error))
        (handler-case (find "a" (list 3) :test #'string=) (type-error () :type-error)))
  (:type-error :type-error :type-error))

(deftest-compiled-only string-eq-list-test.path
  (let ((h0 (%sel-hits)))
    (assoc "Beta" *sel-alist* :test #'string=)
    (member "one" *sel-list* :test #'string=)
    (find "one" *sel-list* :test #'string=)
    (let ((direct (- (%sel-hits) h0)) (h1 (%sel-hits)))
      (assoc "Beta" *sel-alist* :test #'%sel-eq)
      (assoc "Beta" *sel-alist* :test #'string= :key (lambda (x) x))
      (assoc "Beta" *sel-alist* :test #'equal)
      (list direct (- (%sel-hits) h1))))
  (3 0))
