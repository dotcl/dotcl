;;; More pathname operations on a "." directory component: parsing at the start, the middle and the end, together with ".." and with a
;;; name of ".", merging both ways, EQUAL, MAKE-PATHNAME, PATHNAME-MATCH-P, TRANSLATE-PATHNAME and the parts of a namestring. The values
;;; are those of SBCL.

(deftest pathname-dot-directory-boundaries.values
  (list
   (pathname-directory "./a/b.txt") (pathname-directory "a/./b/c") (pathname-directory "./") (pathname-directory "/a/./b/")
   (pathname-directory "a/.") (pathname-directory ".") (pathname-name ".") (pathname-name "./.") (pathname-directory "../x/y")
   (pathname-directory "./../x")
   (namestring "./a/b.txt") (namestring "a/./b/c.txt") (namestring "/a/./b/") (namestring "./")
   (namestring (merge-pathnames "./x/y.txt" "/base/dir/")) (namestring (merge-pathnames "x.txt" "./rel/"))
   (namestring (merge-pathnames "./x.txt" "/base/"))
   (equal (pathname "a/./b") (pathname "a/b")) (equal (pathname "./a") (pathname "a"))
   (namestring (make-pathname :directory '(:relative ".") :name "n"))
   (namestring (make-pathname :directory '(:absolute "tmp" "." "x") :name "n"))
   (pathname-match-p "./sub/f.txt" "./sub/*.txt")
   (namestring (translate-pathname "./sub/f.txt" "./sub/*.txt" "./out/*.dat"))
   (file-namestring "./sub/f.txt") (directory-namestring "./sub/f.txt"))
  ((:relative "." "a") (:relative "a" "." "b") (:relative ".")
   (:absolute "a" "." "b") (:relative "a") nil "." "." (:relative :up "x")
   (:relative "." :up) "./a/b.txt" "a/./b/c.txt" "/a/./b/" "./"
   "/base/dir/./x/y.txt" "./rel/x.txt" "/base/./x.txt" nil nil "./n" "/tmp/./x/n"
   t "./out/f.dat" "f.txt" "./sub/"))
