;;; Asking a Task for its Result when it is a non-generic task (Task.Delay, Task.Run(Action)) says what to
;;; write instead. The hint used to be given only when the object's class was exactly Task: Task.Delay returns a
;;; class derived from it, so the hint was lost.

(defun %dth-message (thunk)
  (handler-case (progn (funcall thunk) "")
    (error (e) (princ-to-string e))))

(deftest-compiled-only dotnet-task-result-hint.delay-task
  (let ((msg (%dth-message (lambda () (dotnet:invoke (dotnet:static "System.Threading.Tasks.Task" "Delay" 1) "Result")))))
    (and (search "plain Task, not a Task<T>" msg) (search "dotnet:await" msg) t))
  t)

(deftest-compiled-only dotnet-task-result-hint.generic-task-has-result
  (dotnet:invoke (dotnet:static-generic "System.Threading.Tasks.Task" "FromResult" '("System.Int32") 7) "Result")
  7)
