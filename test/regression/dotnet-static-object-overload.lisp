;;; Among (X) and (object) overloads of one name, DOTNET:STATIC takes X for an integer that X holds,
;;; although the default binder does not convert an integer to X by itself; the call answered again
;;; from what was kept takes the same one. An integer no typed sibling takes still reaches (object).

(require "dotnet-class")

(defun %soo-type (name types)
  (let* ((assembly (dotnet:static "System.Reflection.Emit.AssemblyBuilder" "DefineDynamicAssembly"
                                  (dotnet:new "System.Reflection.AssemblyName" name)
                                  (dotnet:static "System.Reflection.Emit.AssemblyBuilderAccess" "Run")))
         (type (dotnet:invoke (dotnet:invoke assembly "DefineDynamicModule" name) "DefineType" name
                              (dotnet:static "System.Reflection.TypeAttributes" "Public")))
         (string-type (dotnet:static "System.Type" "GetType" "System.String" t)))
    (dolist (ty types)
      (let ((il (dotnet:invoke
                 (dotnet:invoke type "DefineMethod" "S"
                                (logior (dotnet:static "System.Reflection.MethodAttributes" "Public")
                                        (dotnet:static "System.Reflection.MethodAttributes" "Static"))
                                string-type
                                (dotnet:new-array "System.Type" (dotnet:static "System.Type" "GetType" ty t)))
                 "GetILGenerator")))
        (dotnet:invoke il "Emit" (dotnet:static "System.Reflection.Emit.OpCodes" "Ldstr") ty)
        (dotnet:invoke il "Emit" (dotnet:static "System.Reflection.Emit.OpCodes" "Ret"))))
    (dotnet:invoke type "CreateType")
    name))

(deftest-emitting-only dotnet-static-object-overload.typed-first
  (loop for (name type value) in '(("SooSByte" "System.SByte" 5)
                                   ("SooByte" "System.Byte" 200)
                                   ("SooDecimal" "System.Decimal" 0)
                                   ("SooString" "System.String" 5))
        for holder = (%soo-type name (list type "System.Object"))
        collect (list (dotnet:static holder "S" value) (dotnet:static holder "S" value)))
  (("System.SByte" "System.SByte") ("System.Byte" "System.Byte") ("System.Decimal" "System.Decimal")
   ("System.Object" "System.Object")))

;; The same holds for what a Lisp value converts to: a function to a delegate, a list or vector to an
;; array, a symbol or an integer to an enum.
(deftest-emitting-only dotnet-static-object-overload.converted-first
  (loop for (name type value) in (list (list "SooFunc" "System.Func`2[System.Object,System.Object]" #'identity)
                                       (list "SooList" "System.Object[]" (list 1 2))
                                       (list "SooVector" "System.Object[]" (vector 1 2))
                                       (list "SooKeyword" "System.DayOfWeek" :monday)
                                       (list "SooEnumInteger" "System.DayOfWeek" 5))
        for holder = (%soo-type name (list type "System.Object"))
        collect (list (dotnet:static holder "S" value) (dotnet:static holder "S" value)))
  (("System.Func`2[System.Object,System.Object]" "System.Func`2[System.Object,System.Object]")
   ("System.Object[]" "System.Object[]") ("System.Object[]" "System.Object[]")
   ("System.DayOfWeek" "System.DayOfWeek") ("System.DayOfWeek" "System.DayOfWeek")))

;; A constructor answered from what was kept passes T to an object parameter as the first call did.
(deftest dotnet-static-object-overload.new-t-again
  (loop repeat 3
        collect (dotnet:invoke (dotnet:new "System.Tuple`1[System.Object]" t) "ToString"))
  ("(T)" "(T)" "(T)"))
