;;; A call of an extension method (LINQ) that no overload takes says so, instead of "has no method of that
;;; name": the receiver has no instance method of that name, but extension methods do, and a Lisp function is
;;; matched to a delegate by its number of required parameters.

(defun %denw-message (thunk)
  (handler-case (progn (funcall thunk) "")
    (error (e) (princ-to-string e))))

(deftest-compiled-only dotnet-extension-not-found-wording.lambda-with-too-many-parameters
  (let ((msg (%denw-message
              (lambda ()
                (dotnet:-> (dotnet:new-array "System.Int32" 1 2)
                           ("Select" (lambda (a b c) (list a b c))) "ToArray")))))
    (and (search "extension methods of that name" msg)
         (search "number of required parameters" msg)
         (search "Enumerable.Select" msg)
         (null (search "has no method of that name" msg))
         t))
  t)

(deftest-compiled-only dotnet-extension-not-found-wording.unknown-name-keeps-plain-message
  (let ((msg (%denw-message
              (lambda () (dotnet:invoke (dotnet:new-array "System.Int32" 1 2) "NoSuchMember" 1)))))
    (and (search "has no method of that name" msg) (null (search "extension methods" msg)) t))
  t)

(deftest-compiled-only dotnet-extension-not-found-wording.good-lambda-still-works
  (coerce (dotnet:-> (dotnet:new-array "System.Int32" 1 2) ("Select" (lambda (a) (* a 10))) "ToArray") 'list)
  (10 20))
