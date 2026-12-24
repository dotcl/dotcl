;;; A property called with arguments is the property's value indexed, as in C# (match.Groups[1]): the indexer
;;; of the value takes the arguments. A property whose value has no indexer, or that takes no arguments at all,
;;; says it is a property.

(defun %dpa-match () (dotnet:static "System.Text.RegularExpressions.Regex" "Match" "2026-12" "(?<y>\\d+)-(\\d+)"))

(deftest-compiled-only dotnet-property-with-arguments.indexed-by-number-and-name
  (let ((m (%dpa-match)))
    (list (dotnet:-> m ("Groups" 1) "Value")
          (dotnet:-> m ("Groups" "y") "Value")
          (dotnet:invoke (dotnet:invoke m "Groups" 2) "Value")
          (dotnet:-> m ("Groups" 9) "Success")))
  ("12" "2026" "2026" nil))

(deftest-compiled-only dotnet-property-with-arguments.property-without-indexer-says-so
  (let ((msg (handler-case (progn (dotnet:invoke (%dpa-match) "Success" 1) "")
               (error (e) (princ-to-string e)))))
    (and (search "Match.Success is a property of type Boolean" msg)
         (search "takes no arguments" msg)
         (null (search "has no method of that name" msg))
         t))
  t)
