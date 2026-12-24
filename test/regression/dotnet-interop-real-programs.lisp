;;; Three things found by writing small programs against HttpClient, Task, Linq and System.IO:
;;; a System.Decimal result is a Lisp decimal, and it could not be the receiver of DOTNET:INVOKE;
;;; DOTNET:STATIC-GENERIC gave up on the first overload whose parameter a delegate does not fit
;;; (Array.Sort<T>(T[], Comparison<T>) next to Sort<T>(T[], IComparer<T>)); and calling a static
;;; method with DOTNET:INVOKE said "no method of that name".

(defun dnr-parse-decimal (text) (dotnet:static "System.Decimal" "Parse" text))

(deftest dotnet-interop-real-programs.decimal-receiver
  (list (dotnet:invoke (dnr-parse-decimal "2.50") "ToString")
        (dotnet:invoke (dnr-parse-decimal "2.50") "ToString" "F3")
        (dotnet:invoke (dnr-parse-decimal "-0.10") "ToString")
        (dotnet:invoke (dnr-parse-decimal "0") "ToString")
        (dotnet:invoke (dnr-parse-decimal "79228162514264337593543950335") "ToString")
        (dotnet:invoke (dnr-parse-decimal "1.10") "CompareTo" (dnr-parse-decimal "1.1"))
        (dotnet:invoke (dnr-parse-decimal "1.10") "Equals" (dnr-parse-decimal "1.1"))
        (dotnet:invoke (dnr-parse-decimal "1.10") "Equals" (dnr-parse-decimal "1.2"))
        (dotnet:invoke "x" "Equals" (dnr-parse-decimal "1.1")))
  ("2.50" "2.500" "-0.10" "0" "79228162514264337593543950335" 0 t nil nil))

(defun dnr-comparison (fn) (dotnet:make-delegate "System.Comparison`1[System.Int32]" fn))

(deftest dotnet-interop-real-programs.static-generic-delegate-overload
  (flet ((sorted (items)
           (let ((a (dotnet:new-array "System.Int32")))
             (when items (setq a (apply #'dotnet:new-array "System.Int32" items)))
             (dotnet:static-generic "System.Array" "Sort" '("System.Int32") a (dnr-comparison (lambda (x y) (- y x))))
             (coerce a 'list))))
    (list (sorted '(3 1 2)) (sorted '()) (sorted '(7)) (sorted '(1 1 2 2 0)) (sorted '(-1 5 -9 0))))
  ((3 2 1) nil (7) (2 2 1 1 0) (5 0 -1 -9)))

(deftest dotnet-interop-real-programs.static-generic-icomparer-overload
  (let ((a (dotnet:new-array "System.Int32" 3 1 2)))
    (dotnet:static-generic "System.Array" "Sort" '("System.Int32") a)
    (coerce a 'list))
  (1 2 3))

(deftest dotnet-interop-real-programs.static-method-through-invoke-message
  (let ((msg (handler-case (dotnet:invoke "abc" "Join" "," "x")
               (error (e) (princ-to-string e)))))
    (list (and (search "static one" msg) (search "dotnet:static" msg) t)
          (and (search "has no method of that name" msg) t)))
  (t nil))

(deftest dotnet-interop-real-programs.instance-method-through-static-message
  (let ((msg (handler-case (dotnet:static "System.String" "ToUpper" "abc")
               (error (e) (princ-to-string e)))))
    (list (and (search "instance one" msg) (search "dotnet:invoke" msg) t)))
  (t))

(deftest dotnet-interop-real-programs.unknown-method-message-unchanged
  (let ((msg (handler-case (dotnet:invoke "abc" "NoSuchThingAtAll")
               (error (e) (princ-to-string e)))))
    (list (and (search "has no method of that name" msg) t)
          (and (search "static one" msg) t)))
  (t nil))
