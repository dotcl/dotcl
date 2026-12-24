;;; PARSE-NAMESTRING with :START / :END outside the string is a type-error, not a program-error
;;; carrying a .NET message.

(defmacro %tepn (form)
  `(handler-case ,form
     (type-error (e) (list (type-error-datum e) (type-error-expected-type e)))
     (error (e) (list :other (type-of e)))))

(deftest type-error-parse-namestring.bad-start
  (list (second (%tepn (parse-namestring "a.b" nil *default-pathname-defaults* :start 5)))
        (%tepn (parse-namestring "a.b" nil *default-pathname-defaults* :start 'a)))
  ((integer 0 3) (a unsigned-byte)))

(deftest type-error-parse-namestring.bad-end
  (list (%tepn (parse-namestring "a.b" nil *default-pathname-defaults* :end -1))
        (second (%tepn (parse-namestring "a.b" nil *default-pathname-defaults* :end 9)))
        (second (%tepn (parse-namestring "a.b" nil *default-pathname-defaults* :start 2 :end 1))))
  ((-1 (or null unsigned-byte)) (cons (integer 0 3) (integer 0 3)) (cons (integer 0 3) (integer 2 3))))

(deftest type-error-parse-namestring.still-works
  (list (namestring (parse-namestring "a.b")) (namestring (parse-namestring "xa.by" nil *default-pathname-defaults* :start 1 :end 4))
        (namestring (parse-namestring "a.b" nil *default-pathname-defaults* :start 1)))
  ("a.b" "a.b" ".b"))
