;;; A "." directory component is an ordinary directory name, as SBCL parses it: it
;;; stays in the pathname and in the namestring, and merging keeps it.

(deftest pathname-dot-directory.parse
  (list (pathname-directory (parse-namestring "./rel/file.dat"))
        (pathname-directory (parse-namestring "a/./b/c.txt"))
        (pathname-directory (parse-namestring "./"))
        (pathname-directory (parse-namestring "a/.")))
  ((:relative "." "rel")
   (:relative "a" "." "b")
   (:relative ".")
   (:relative "a")))

(deftest pathname-dot-directory.namestring-round-trip
  (mapcar (lambda (s) (namestring (parse-namestring s)))
          '("./rel/file.dat" "a/./b/c.txt" "/a/./b" "./x/name.txt"))
  ("./rel/file.dat" "a/./b/c.txt" "/a/./b" "./x/name.txt"))

(deftest pathname-dot-directory.merge-keeps-dot
  (namestring
   (merge-pathnames "./rel/file.dat"
                    (make-pathname :directory '(:relative "def" "sub"))))
  "def/sub/./rel/file.dat")

(deftest pathname-dot-directory.equal-distinguishes-dot
  (equal (pathname "a/./b") (pathname "a/b"))
  nil)

(deftest pathname-dot-directory.make-pathname-writes-dot
  (namestring (make-pathname :directory '(:relative "." "x")
                             :name "n" :type "txt"))
  "./x/n.txt")
