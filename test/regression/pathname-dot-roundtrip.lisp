;;; A name that holds a dot and has no type prints with the dot quoted, so the namestring reads back as
;;; the same pathname; a quoted dot in a namestring is part of the piece. A dot that splits name from
;;; type, and a dotfile, are unchanged.

(defmacro deftest-unless-windows (name form &rest expected)
  `(unless (find :windows *features*)
     (deftest ,name ,form ,@expected)))

(defun %pdr-roundtrip (p)
  (let ((q (pathname (namestring p))))
    (list (namestring p) (pathname-name q) (pathname-type q) (equal p q))))

(deftest pathname-dot-roundtrip.plain-spelling
  (mapcar #'namestring
          (list (make-pathname :name "a.b") (make-pathname :name "a.b.c") (make-pathname :name ".a.b")
                (make-pathname :name "a" :type "b.c") (make-pathname :name "a.b" :directory '(:absolute "d"))
                (make-pathname :defaults "x/y.z.w" :type nil)))
  ("a.b" "a.b.c" ".a.b" "a.b.c" "/d/a.b" "x/y.z"))

(deftest pathname-dot-roundtrip.file-namestring
  (file-namestring (make-pathname :name "my.tool-1.2" :directory '(:absolute "x")))
  "my.tool-1.2")

(deftest pathname-dot-roundtrip.dotnet-gets-the-file-name
  (dotnet:static "System.IO.Path" "GetFileName" (namestring (make-pathname :name "my.tool-1.2" :directory '(:absolute "x"))))
  "my.tool-1.2")

;;; Not on Windows: there a backslash separates directories.
(deftest-unless-windows pathname-dot-roundtrip.quoted-dot-is-read
  (let ((p (parse-namestring "d/a\\.b"))) (list (pathname-name p) (pathname-type p) (namestring p)))
  ("a.b" nil "d/a.b"))

(deftest-unless-windows pathname-dot-roundtrip.literal-in-a-fasl
  (let ((p '#.(make-pathname :name "a.b"))) (list (pathname-name p) (pathname-type p)))
  ("a.b" nil))

(deftest pathname-dot-roundtrip.unchanged
  (list (%pdr-roundtrip (make-pathname :name "a" :type "b"))
        (%pdr-roundtrip (make-pathname :name "a.b" :type "c"))
        (%pdr-roundtrip (make-pathname :name ".a"))
        (%pdr-roundtrip (make-pathname :name "a"))
        (%pdr-roundtrip (make-pathname :name "."))
        (%pdr-roundtrip (make-pathname :name "a" :type :wild))
        (list (pathname-name #p"a.b.c") (pathname-type #p"a.b.c"))
        (list (pathname-name #p"x/.git") (pathname-type #p"x/.git")))
  (("a.b" "a" "b" t)
   ("a.b.c" "a.b" "c" t)
   (".a" ".a" nil t)
   ("a" "a" nil t)
   ("." "." nil t)
   ("a.*" "a" :wild t)
   ("a.b" "c")
   (".git" nil)))
