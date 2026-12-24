;;; MAKE-PATHNAME rejects components that are not of the component types (CLHS 19.2.1): a symbol or list
;;; where a string belongs, a directory that does not start with :ABSOLUTE / :RELATIVE or holds an
;;; element that is not a string / :WILD / :WILD-INFERIORS / :UP / :BACK, a :CASE that is not
;;; :LOCAL / :COMMON, a non-designator :DEFAULTS.

(defun %mpv-error-p (thunk)
  (handler-case (progn (funcall thunk) nil) (type-error () t)))

(deftest make-pathname-validates.bad-components
  (mapcar #'%mpv-error-p
          (list (lambda () (make-pathname :name 'a))
                (lambda () (make-pathname :name :foo))
                (lambda () (make-pathname :name '(a)))
                (lambda () (make-pathname :type 'a))
                (lambda () (make-pathname :device :foo))
                (lambda () (make-pathname :version :foo))
                (lambda () (make-pathname :version 'x))
                (lambda () (make-pathname :directory '("a")))
                (lambda () (make-pathname :directory '(:absolute :foo "b")))
                (lambda () (make-pathname :directory '(:absolute 1)))
                (lambda () (make-pathname :directory '(:absolute nil)))
                (lambda () (make-pathname :directory :absolute))
                (lambda () (make-pathname :directory :unspecific))
                (lambda () (make-pathname :directory 5))
                (lambda () (make-pathname :directory '(:absolute . "a")))
                (lambda () (make-pathname :name "a" :case :foo))
                (lambda () (make-pathname :name "a" :case nil))
                (lambda () (make-pathname :defaults 5))))
  (t t t t t t t t t t t t t t t t t t))

(deftest make-pathname-validates.good-components
  (list (namestring (make-pathname :name "a" :type "b"))
        (namestring (make-pathname :directory '(:absolute "a" "b")))
        (namestring (make-pathname :directory '(:relative "a")))
        (namestring (make-pathname :directory '(:absolute "a" :up "b")))
        (namestring (make-pathname :directory "a"))
        (namestring (make-pathname :directory nil :name "n"))
        (namestring (make-pathname :directory '(:absolute)))
        (namestring (make-pathname :directory '(:relative)))
        (pathname-name (make-pathname :name :wild))
        (pathname-name (make-pathname :name :unspecific))
        (pathname-type (make-pathname :type :wild))
        (pathname-version (make-pathname :version :newest))
        (pathname-version (make-pathname :version 3))
        (pathname-directory (make-pathname :directory '(:absolute :wild "b")))
        (pathname-directory (make-pathname :directory '(:absolute :wild-inferiors "b")))
        (pathname-directory (make-pathname :directory :wild))
        (namestring (make-pathname :name "a" :case :local))
        (namestring (make-pathname :name "a" :case :common))
        (namestring (make-pathname :defaults "/x/y.z" :name "q"))
        (namestring (make-pathname :defaults (make-pathname :name "d") :type "t")))
  ("a.b" "/a/b/" "a/" "/a/../b/" "/a/" "n" "/" "" :wild :unspecific :wild :newest 3
   (:absolute :wild "b") (:absolute :wild-inferiors "b") (:absolute :wild-inferiors)
   "a" "A" "/x/q.z" "d.t"))
