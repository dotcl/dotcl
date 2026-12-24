;;; Three things found by writing a minimal API handler, Task.Run bodies and reflection calls in Lisp:
;;; a delegate that returns Task / Task<T> got null when the Lisp function returned NIL or a plain value (ASP.NET
;;; Core answers 500); Task.Run(lambda) ran the lambda three times (the generic inference called it to find
;;; TResult, once per candidate overload, before the real run); and a small fixnum put into an object parameter
;;; or an object[] was an Int64, so MethodBase.Invoke(null, new object[] { 3, 9 }) failed for an (int, int) method.

(defun dnr2-delegate (type fn) (dotnet:make-delegate type fn))

(deftest dotnet-interop-real-programs-2.task-delegate-nil
  (let* ((d (dnr2-delegate "System.Func`1[System.Threading.Tasks.Task]" (lambda () nil)))
         (tk (dotnet:invoke d "Invoke")))
    (list (and tk t)
          (dotnet:invoke (dotnet:invoke tk "get_Status") "ToString")
          (dotnet:await tk)))
  (t "RanToCompletion" nil))

(deftest dotnet-interop-real-programs-2.task-t-delegate-plain-value
  (flet ((run (type value) (dotnet:await (dotnet:invoke (dnr2-delegate type (lambda () value)) "Invoke"))))
    (list (run "System.Func`1[System.Threading.Tasks.Task`1[System.String]]" "s")
          (run "System.Func`1[System.Threading.Tasks.Task`1[System.String]]" nil)
          (run "System.Func`1[System.Threading.Tasks.Task`1[System.Int32]]" 0)
          (run "System.Func`1[System.Threading.Tasks.Task`1[System.Int32]]" -2147483648)
          (run "System.Func`1[System.Threading.Tasks.Task`1[System.Int64]]" 1099511627776)
          (run "System.Func`1[System.Threading.Tasks.Task`1[System.Double]]" 2.5d0)))
  ("s" nil 0 -2147483648 1099511627776 2.5d0))

(deftest dotnet-interop-real-programs-2.task-t-delegate-returns-a-task
  (let* ((own (dotnet:static-generic "System.Threading.Tasks.Task" "FromResult" '("System.String") "kept"))
         (d1 (dnr2-delegate "System.Func`1[System.Threading.Tasks.Task`1[System.String]]" (lambda () own)))
         (d2 (dnr2-delegate "System.Func`1[System.Threading.Tasks.Task`1[System.String]]"
                            (lambda () (dotcl:async (dotcl:await (dotnet:static "System.Threading.Tasks.Task" "Delay" 5)) "from async"))))
         (d3 (dnr2-delegate "System.Func`1[System.Threading.Tasks.Task`1[System.Int32]]"
                            (lambda () (dotcl:async 41)))))
    (list (dotnet:await (dotnet:invoke d1 "Invoke"))
          (dotnet:await (dotnet:invoke d2 "Invoke"))
          (dotnet:await (dotnet:invoke d3 "Invoke"))))
  ("kept" "from async" 41))

(deftest dotnet-interop-real-programs-2.task-run-runs-the-lambda-once
  (let ((calls 0) (lock (dotnet:new "System.Object")))
    (flet ((bump () (dotnet:static "System.Threading.Monitor" "Enter" lock) (incf calls) (dotnet:static "System.Threading.Monitor" "Exit" lock)))
      (let ((r (dotnet:await (dotnet:static "System.Threading.Tasks.Task" "Run" (lambda () (bump) 42)))))
        (sleep 0.1)
        (list r calls))))
  (42 1))

(deftest dotnet-interop-real-programs-2.task-run-many-and-values
  (let ((calls 0) (lock (dotnet:new "System.Object")))
    (flet ((bump () (dotnet:static "System.Threading.Monitor" "Enter" lock) (incf calls) (dotnet:static "System.Threading.Monitor" "Exit" lock)))
      (let* ((tasks (loop for i below 8 collect (let ((i i)) (dotnet:static "System.Threading.Tasks.Task" "Run" (lambda () (bump) (* i i))))))
             (vals (mapcar #'dotnet:await tasks)))
        (list vals calls
              (dotnet:await (dotnet:static "System.Threading.Tasks.Task" "Run" (lambda () nil)))
              (dotnet:await (dotnet:static "System.Threading.Tasks.Task" "Run" (lambda () "str")))
              (dotnet:await (dotnet:static "System.Threading.Tasks.Task" "Run" (lambda () (dotcl:async 7))))))))
  ((0 1 4 9 16 25 36 49) 8 nil "str" 7))

(deftest dotnet-interop-real-programs-2.task-run-error-is-contained
  (let ((tk (dotnet:static "System.Threading.Tasks.Task" "Run" (lambda () (error "boom")))))
    (list (dotnet:await tk) (dotnet:invoke (dotnet:invoke tk "get_Status") "ToString")))
  (nil "RanToCompletion"))

(deftest dotnet-interop-real-programs-2.small-fixnum-in-object-array-is-int
  (let ((m (dotnet:invoke (dotnet:resolve-type "System.Math") "GetMethod" "Max"
                          (dotnet:new-array "System.Type" (dotnet:resolve-type "System.Int32") (dotnet:resolve-type "System.Int32"))))
        (m64 (dotnet:invoke (dotnet:resolve-type "System.Math") "GetMethod" "Max"
                            (dotnet:new-array "System.Type" (dotnet:resolve-type "System.Int64") (dotnet:resolve-type "System.Int64")))))
    (list (dotnet:invoke m "Invoke" nil (dotnet:new-array "System.Object" 3 9))
          (dotnet:invoke m "Invoke" nil (dotnet:new-array "System.Object" 2147483647 -2147483648))
          (dotnet:invoke m "Invoke" nil (dotnet:new-array "System.Object" 0 0))
          (handler-case (dotnet:invoke m "Invoke" nil (dotnet:new-array "System.Object" 2147483648 1))
            (error () :out-of-int-range))
          (dotnet:invoke m64 "Invoke" nil (dotnet:new-array "System.Object" 2147483648 1))))
  (9 2147483647 0 :out-of-int-range 2147483648))

(deftest dotnet-interop-real-programs-2.task-run-result-property
  (let ((tk (dotnet:static "System.Threading.Tasks.Task" "Run" (lambda () 42))))
    (dotnet:await tk)
    (list (dotnet:invoke tk "get_Result")
          (dotnet:invoke (dotnet:invoke tk "get_Status") "ToString")))
  (42 "RanToCompletion"))
