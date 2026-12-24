;;; regression: skip-under-interp
;;; Where the value of an argument can pick the overload, a call answers the same whatever was
;;; called before it.

(defun %dbv (class method &rest args)
  (handler-case (apply #'dotnet:invoke (dotnet:new class) method args)
    (error () :error)))

(defun %dbv-same-after (class method first then)
  (let ((alone (apply #'%dbv class method then)))
    (apply #'%dbv class method first)
    (equal alone (apply #'%dbv class method then))))

(deftest dotnet-remembered-overload-by-value-generic
  (let ((c "DotCL.TestSupport.ByValueGeneric"))
    (list (%dbv c "Put" "a" 300) (%dbv c "Put" "a" 5) (%dbv c "Put" "a" 300)
          (%dbv c "Day" 1 "nothing") (%dbv c "Day" 1 "Monday") (%dbv c "Day" 1 "nothing")))
  ("int" :error "int" "string" :error "string"))

(deftest dotnet-remembered-overload-by-value-optional
  (let ((c "DotCL.TestSupport.ByValueOptional"))
    (list (%dbv-same-after c "Put" '(300) '(5))
          (%dbv-same-after c "Put" '(5) '(300))))
  (t t))
