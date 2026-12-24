;;; A wrong argument to a method that List<T> also implements for two interfaces (Add) is reported as a wrong
;;; argument, with the type it could not convert to, not as a disagreement between ICollection<T> and IList.
;;; A member that has no public method of its own (IsReadOnly) still reports the disagreement.

(defun %dlw-list () (dotnet:new (dotnet:make-generic-type "System.Collections.Generic.List" (list "System.Int32"))))

(defun %dlw-message (thunk)
  (handler-case (progn (funcall thunk) "")
    (error (e) (princ-to-string e))))

(deftest-compiled-only dotnet-list-add-wrong-type.string-for-int
  (let ((msg (%dlw-message (lambda () (dotnet:invoke (%dlw-list) "Add" "str")))))
    (and (search "Int32" msg) (null (search "separately" msg)) t))
  t)

(deftest-compiled-only dotnet-list-add-wrong-type.too-big-for-int
  (let ((msg (%dlw-message (lambda () (dotnet:invoke (%dlw-list) "Add" (expt 2 40))))))
    (and (search "Int32" msg) (null (search "separately" msg)) t))
  t)

(deftest-compiled-only dotnet-list-add-wrong-type.good-call-still-works
  (let ((l (%dlw-list))) (dotnet:invoke l "Add" 3) (dotnet:invoke l "Count"))
  1)

(deftest-compiled-only dotnet-list-add-wrong-type.no-public-method-still-ambiguous
  (let ((msg (%dlw-message (lambda () (dotnet:invoke (%dlw-list) "IsReadOnly")))))
    (and (search "separately" msg) t))
  t)
