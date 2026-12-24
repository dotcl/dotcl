;;; MAKE-PACKAGE's :USE and :NICKNAMES are lists: anything else is a TYPE-ERROR whose datum is the
;;; argument and whose expected type is LIST, and no package is made.

(defun %mpl-error (thunk)
  (handler-case (progn (funcall thunk) :no-error)
    (type-error (c) (list :type-error (type-error-datum c) (type-error-expected-type c)))
    (error (c) (list :other (type-of c)))))

(deftest make-package-list.use-atom
  (list (%mpl-error (lambda () (make-package "MPL-A" :use 5)))
        (find-package "MPL-A"))
  ((:type-error 5 list) nil))

(deftest make-package-list.nicknames-symbol
  (list (%mpl-error (lambda () (make-package "MPL-B" :nicknames 'foo)))
        (find-package "MPL-B"))
  ((:type-error foo list) nil))

(deftest make-package-list.dotted
  (%mpl-error (lambda () (make-package "MPL-C" :use '("CL" . "CL-USER"))))
  (:type-error ("CL" . "CL-USER") list))

(deftest make-package-list.string-is-not-a-list
  (%mpl-error (lambda () (make-package "MPL-D" :nicknames "MPL-D-NICK")))
  (:type-error "MPL-D-NICK" list))

(deftest make-package-list.proper-lists-still-work
  (let ((p (make-package "MPL-E" :use '("CL") :nicknames '("MPL-E-N" "MPL-E-M"))))
    (prog1 (list (package-name p) (sort (copy-list (package-nicknames p)) #'string<)
                 (and (member (find-package "CL") (package-use-list p)) t))
      (delete-package p)))
  ("MPL-E" ("MPL-E-M" "MPL-E-N") t))

(deftest make-package-list.empty-lists
  (let ((p (make-package "MPL-F" :use nil :nicknames nil)))
    (prog1 (list (package-use-list p) (package-nicknames p)) (delete-package p)))
  (nil nil))

(deftest make-package-list.first-occurrence-counts
  (let ((p (make-package "MPL-G" :use nil :use 5)))
    (prog1 (package-use-list p) (delete-package p)))
  nil)
