;;; A :START1 / :START2 / :END1 / :END2 of the string comparison functions that is not an integer
;;; names UNSIGNED-BYTE (a start) or (OR NULL UNSIGNED-BYTE) (an end), not INTEGER.

(defmacro %tesc (form)
  `(handler-case ,form
     (type-error (e) (list (type-error-datum e) (type-error-expected-type e)))
     (error (e) (list :other (type-of e)))))

(deftest type-error-string-compare.start
  (list (%tesc (string= "abc" "abd" :start1 'a)) (%tesc (string< "abc" "abd" :start2 1.5))
        (%tesc (string-equal "abc" "abd" :start1 "x")))
  ((a unsigned-byte) (1.5 unsigned-byte) ("x" unsigned-byte)))

(deftest type-error-string-compare.end
  (list (%tesc (string= "abc" "abd" :end1 'a)) (%tesc (string-lessp "abc" "abd" :end2 1.5))
        (%tesc (string/= "abc" "abd" :start1 1 :end1 #\a)))
  ((a (or null unsigned-byte)) (1.5 (or null unsigned-byte)) (#\a (or null unsigned-byte))))

(deftest type-error-string-compare.still-works
  (list (string= "abc" "abd" :end1 2 :end2 2) (string< "abc" "abd" :start1 2 :start2 2)
        (string-equal "xABc" "abC" :start1 1))
  (t 2 t))
