;;; The no-overload message of a call that takes a ref parameter (Interlocked.Increment(ref int)) points at
;;; dotnet:call-out, as it does for an out parameter: a ref argument is supplied by the caller, so only the out
;;; parameters are left out of the count. The argument classes it lists read as Lisp types (character, function),
;;; not as the runtime's class names (LispChar, LispFunction).

(defun %drh-message (thunk)
  (handler-case (progn (funcall thunk) "")
    (error (e) (princ-to-string e))))

(deftest-compiled-only dotnet-ref-hint-and-argument-names.ref-parameter-points-to-call-out
  (let ((msg (%drh-message (lambda ()
                             (dotnet:static "System.Threading.Interlocked" "Increment"
                                            (dotnet:new-array "System.Int32" 5))))))
    (and (search "dotnet:call-out" msg) t))
  t)

(deftest-compiled-only dotnet-ref-hint-and-argument-names.call-out-with-ref-works
  (multiple-value-list (dotnet:call-out "System.Threading.Interlocked" "Increment" 5))
  (6 6))

(deftest-compiled-only dotnet-ref-hint-and-argument-names.argument-classes-read-as-lisp-types
  (let ((msg (%drh-message (lambda () (dotnet:static "System.Math" "Sqrt" #\a #\b))))
        (msg2 (%drh-message (lambda () (dotnet:static "System.Math" "Sqrt" (lambda (x) x) 1)))))
    (list (and (search "(character, character)" msg) (null (search "LispChar" msg)) t)
          (and (search "(function, integer)" msg2) (null (search "LispFunction" msg2)) t)))
  (t t))
