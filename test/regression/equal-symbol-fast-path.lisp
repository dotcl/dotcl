;;; EQUAL on two symbols compares identity without falling through the other atom paths.

(deftest equal-symbol-fast-path.values
  (let ((s1 (make-symbol "ESFP-X"))
        (s2 (make-symbol "ESFP-X")))
    (list (equal 'a 'a) (equal 'a 'b)
          (equal :k :k) (equal :k :j)
          (equal s1 s2) (equal s1 s1)
          (equal nil nil) (equal t t) (equal nil t)
          (equal nil 'a) (equal t 'a)
          (equal 'a "a") (equal 'a 1) (equal 'a '("a"))
          (equal 1 1) (equal 1 1.0) (equal #\a #\a)
          (equal (list 'a 'b) (list 'a 'b))
          (equal (list 'a 'b) (list 'a 'c))
          (equal (cons 'a "x") (cons 'a "x"))
          (equal "ab" "ab") (equal "ab" "ac")
          (equal #*101 #*101) (equal #*101 #*100)))
  (t nil t nil nil t t t nil nil nil nil nil nil t nil t t nil t t nil t nil))

(deftest equal-symbol-fast-path.dotted-tails
  (list (equal (cons 'a 'b) (cons 'a 'b))
        (equal (cons 'a 'b) (cons 'a 'c))
        (equal (cons 'a 'b) (cons 'a "b"))
        (equal '(a . b) '(a b))
        (equal 'a (make-symbol "A"))
        (equal 'cl:car 'car))
  (t nil nil nil nil t))
