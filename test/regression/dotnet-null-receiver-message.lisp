;;; A member call on NIL says what NIL stands for here: a .NET null, such as the result of Type.GetMethod for a
;;; name the type does not have, or a property that is not set. A receiver that is some other Lisp value
;;; (a list) keeps the plain "must be a .NET object, string, character or number" wording.

(defun %dnr-message (thunk)
  (handler-case (progn (funcall thunk) "")
    (error (e) (princ-to-string e))))

(deftest-compiled-only dotnet-null-receiver-message.nil-means-a-dotnet-null
  (let ((msg (%dnr-message
              (lambda ()
                (dotnet:invoke (dotnet:invoke (dotnet:resolve-type "System.String") "GetMethod" "NoSuchMethod")
                               "Invoke" "a" nil)))))
    (list (and (search "receiver of Invoke is NIL" msg) t)
          (and (search ".NET null" msg) t)))
  (t t))

(deftest-compiled-only dotnet-null-receiver-message.other-values-keep-the-plain-wording
  (let ((msg (%dnr-message (lambda () (dotnet:invoke '(1 2) "GetEnumerator")))))
    (and (search "must be a .NET object, string, character or number" msg)
         (null (search "receiver of" msg)) t))
  t)
