;;; LOGICAL-PATHNAME accepts only text that is a logical namestring (CLHS 19.3.1): words of letters,
;;; digits, - and *; ; between directories; name[.type[.version]] with a positive integer, * or NEWEST version.

(setf (logical-pathname-translations "lpns") '(("*.*.*" "/tmp/*.*")))

(defun %lpns-error-p (s)
  (handler-case (progn (logical-pathname s) nil) (type-error () t)))

(deftest logical-pathname-namestring-syntax.invalid
  (mapcar #'%lpns-error-p
          '("lpns:a b;c.d" "lpns:a/b.c" "lpns:a;b.c.d" "lpns:a;b.c.-3" "lpns:a;b.c.0" "lpns:a_b;c.d"
            "lpns:a;;b" "lpns:a;b?.c" "lpns:a;b.c.d.e" "lpns:.b" "lpns:a." "lpns:a~b" "lpns:a;..;b.c"
            "lpns:a;b.c.3.4" "lpns:a;b.c.1x" "lpns:a:b" "lpns:a;b:c.d" "lpns:a;b.c."))
  (t t t t t t t t t t t t t t t t t t))

(deftest logical-pathname-namestring-syntax.valid
  (mapcar (lambda (s) (namestring (logical-pathname s)))
          '("lpns:a;b.c.3" "lpns:a;b.c.newest" "lpns:a;b.c.*" "lpns:a-b;c-d.e" "lpns:a;b" "lpns:;a;b"
            "lpns:;b" "lpns:**;a.b" "lpns:a;*b*.c" "lpns:a;b;c;d.e" "LPNS:A;B.C.1" "lpns:a;b.*.*" "lpns:a;" "lpns:a.b"))
  ("LPNS:A;B.C.3" "LPNS:A;B.C.NEWEST" "LPNS:A;B.C.*" "LPNS:A-B;C-D.E" "LPNS:A;B" "LPNS:;A;B" "LPNS:;B"
   "LPNS:**;A.B" "LPNS:A;*B*.C" "LPNS:A;B;C;D.E" "LPNS:A;B.C.1" "LPNS:A;B.*.*" "LPNS:A;" "LPNS:A.B"))
