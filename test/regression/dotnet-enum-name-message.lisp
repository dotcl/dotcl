;;; A string that names no member of an enum parameter's type is a type error that names the enum and lists its
;;; members, not the runtime's "Requested value 'x' was not found."; names and integers still convert.

(defun %dem-message (thunk)
  (handler-case (progn (funcall thunk) "")
    (error (e) (list (type-of e) (princ-to-string e)))))

(deftest-compiled-only dotnet-enum-name-message.unknown-name
  (let ((r (%dem-message (lambda () (dotnet:static "System.String" "Equals" "a" "A" "NoSuchComparison")))))
    (and (consp r) (eq (first r) 'type-error)
         (search "Cannot convert \"NoSuchComparison\" to the .NET enum StringComparison" (second r))
         (search "OrdinalIgnoreCase" (second r))
         t))
  t)

(deftest-compiled-only dotnet-enum-name-message.names-and-integers-convert
  (list (dotnet:static "System.String" "Equals" "a" "A" "OrdinalIgnoreCase")
        (dotnet:static "System.String" "Equals" "a" "A" "ordinalignorecase")
        (dotnet:static "System.String" "Equals" "a" "A" 5)
        (dotnet:static "System.String" "Equals" "a" "A" 4))
  (t t t nil))
