;;; TRANSLATE-PATHNAME: the character a ? of the from-pattern matched goes where the to-pattern has a ?
;;; (or a *), in order with the pieces the *s matched.

(defun %tpq (s from to) (namestring (translate-pathname s from to)))

(deftest translate-pathname-question-mark.question
  (list (%tpq "/a/bcd.c" "/a/b?d.c" "/x/?.d")
        (%tpq "/a/bcd.c" "/a/b?d.c" "/x/*.d")
        (%tpq "/a/bcd.c" "/a/b*d.c" "/x/?.d")
        (%tpq "/a/bcd.c" "/a/b?d.c" "/x/z?z.d")
        (%tpq "/a/bcd.c" "/a/b??.c" "/x/??.d")
        (%tpq "/a/xbcd/f.c" "/a/?bcd/*.c" "/x/?/*.d")
        (%tpq "/a/bcd.c" "/a/*b?d.c" "/x/*-?.d"))
  ("/x/c.d" "/x/bcd.d" "/x/c.d" "/x/zcz.d" "/x/cd.d" "/x/x/f.d" "/x/-c.d"))

(deftest translate-pathname-question-mark.unchanged
  (list (%tpq "/a/bcd.c" "/a/b?d.c" "/x/q.d")
        (%tpq "/a/bcd.c" "/a/b?d.c" "/x/*.*")
        (%tpq "/a/bcd.c" "/a/*.c" "/x/*.d")
        (%tpq "/a/bcd.c" "/a/*.*" "/x/*.*")
        (%tpq "/a/bcd.c" "/a/**/*.c" "/x/**/*.d"))
  ("/x/q.d" "/x/bcd.c" "/x/bcd.d" "/x/bcd.c" "/x/bcd.d"))
