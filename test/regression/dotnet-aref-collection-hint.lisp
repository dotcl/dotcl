;;; AREF and LOOP ACROSS take arrays. For a .NET collection that is not an array (List, HashSet,
;;; MatchCollection) the error says how to read it, instead of only "not an array".

(defun %dah-message (thunk)
  (handler-case (progn (funcall thunk) "")
    (error (e) (princ-to-string e))))

(deftest-compiled-only dotnet-aref-collection-hint.across-a-list
  (let* ((l (dotnet:new (dotnet:make-generic-type "System.Collections.Generic.List" (list "System.Int32"))))
         (msg (progn (dotnet:invoke l "Add" 1) (%dah-message (lambda () (loop for x across l count t))))))
    (and (search "not an array" msg) (search "(coerce x 'vector)" msg) t))
  t)

(deftest-compiled-only dotnet-aref-collection-hint.coerced-and-arrays-work
  (let ((l (dotnet:new (dotnet:make-generic-type "System.Collections.Generic.List" (list "System.Int32"))))
        (a (dotnet:new-array "System.Int32" 1 2 3)))
    (dotnet:invoke l "Add" 5)
    (list (loop for x across (coerce l 'vector) collect x)
          (loop for x across a collect x)))
  ((5) (1 2 3)))

(deftest-compiled-only dotnet-aref-collection-hint.plain-non-array-keeps-plain-message
  (let ((msg (%dah-message (lambda () (aref 5 0)))))
    (and (search "not an array" msg) (null (search "coerce" msg)) t))
  t)
