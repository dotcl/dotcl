;;; TRANSLATE-LOGICAL-PATHNAME goes on while the result is a logical pathname (a rule into another
;;; logical host), as CLHS 19.4 has it; the result is a physical pathname. A loop between hosts is an error.

(setf (logical-pathname-translations "lprt2") '(("a;*.*.*" "/tmp/lprt2a/*.*")))
(setf (logical-pathname-translations "lprt3") '(("*.*.*" "lprt2:a;*.*.*")))
(setf (logical-pathname-translations "lprt4") (list (list "*.*.*" (logical-pathname "lprt2:a;*.*.*"))))
(setf (logical-pathname-translations "lprt5") '(("*.*.*" "lprt3:*.*.*")))
(setf (logical-pathname-translations "lprtl") '(("*.*.*" "lprtl2:*.*.*")))
(setf (logical-pathname-translations "lprtl2") '(("*.*.*" "lprtl:*.*.*")))
(setf (logical-pathname-translations "lprtd") '(("src;**;*.*.*" "/x/**/*.*") ("*.*.*" "/y/*.*")))

(deftest logical-pathname-recursive-translation.chain
  (list (namestring (translate-logical-pathname "lprt3:x.y"))
        (namestring (translate-logical-pathname "lprt4:x.y"))
        (namestring (translate-logical-pathname "lprt5:x.y"))
        (typep (translate-logical-pathname "lprt3:x.y") 'logical-pathname))
  ("/tmp/lprt2a/x.y" "/tmp/lprt2a/x.y" "/tmp/lprt2a/x.y" nil))

(deftest logical-pathname-recursive-translation.single-step-unchanged
  (list (namestring (translate-logical-pathname "lprt2:a;x.y"))
        (namestring (translate-logical-pathname "lprtd:src;a;b.lisp"))
        (namestring (translate-logical-pathname "lprtd:q.txt"))
        (namestring (translate-logical-pathname "/tmp/foo.txt")))
  ("/tmp/lprt2a/x.y" "/x/a/b.lisp" "/y/q.txt" "/tmp/foo.txt"))

(deftest logical-pathname-recursive-translation.loop-is-an-error
  (handler-case (progn (translate-logical-pathname "lprtl:x.y") :no-error)
    (error () :error))
  :error)
