;;; (:ABSOLUTE :HOME ...) is accepted as a directory (the SBCL extension that pathname-utils and other
;;; libraries write); MAKE-PATHNAME still rejects other symbols, and :HOME anywhere but right after :ABSOLUTE.

(deftest make-pathname-home-directory.accepted
  (list (pathname-directory (make-pathname :directory '(:absolute :home)))
        (pathname-directory (make-pathname :directory '(:absolute :home "x"))))
  ((:absolute :home) (:absolute :home "x")))

(deftest make-pathname-home-directory.still-strict
  (list (handler-case (progn (make-pathname :directory '(:relative :home)) :ok) (error () :error))
        (handler-case (progn (make-pathname :directory '(:absolute "a" :home)) :ok) (error () :error))
        (handler-case (progn (make-pathname :directory '(:absolute :bogus)) :ok) (error () :error)))
  (:error :error :error))
