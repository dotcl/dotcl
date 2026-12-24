;;; A type name that missed once (a speculative lookup such as "System.Collections.Generic.List"
;;; before its arity suffix is added) is not searched again until the set of loaded assemblies
;;; changes: the search used to repeat its failing Assembly.Load calls on every lookup, and each
;;; one raises AssemblyResolve (about 150 us a lookup; a hunchentoot request did one).

(defvar *dtmc-events* 0)
(defvar *dtmc-handler*
  (dotnet:make-delegate "System.ResolveEventHandler"
                        (lambda (s a) (declare (ignore s a)) (incf *dtmc-events*) nil)))

(defun dtmc-miss (name)
  (handler-case (dotnet:resolve-type name) (error () :miss)))

(deftest-emitting-only dotnet-type-miss-cached.repeated-miss-searches-once
  (progn
    (dotnet:invoke (dotnet:static "System.AppDomain" "CurrentDomain") "add_AssemblyResolve" *dtmc-handler*)
    (unwind-protect
         (progn
           (dtmc-miss "System.Dtmc.NoSuchTypeAnywhere")
           (setq *dtmc-events* 0)
           (dotimes (i 20) (dtmc-miss "System.Dtmc.NoSuchTypeAnywhere"))
           *dtmc-events*)
      (dotnet:invoke (dotnet:static "System.AppDomain" "CurrentDomain") "remove_AssemblyResolve" *dtmc-handler*)))
  0)

(deftest-emitting-only dotnet-type-miss-cached.still-a-miss
  (list (dtmc-miss "System.Dtmc.NoSuchTypeAnywhere") (dtmc-miss "System.Dtmc.NoSuchTypeAnywhere"))
  (:miss :miss))

(deftest-emitting-only dotnet-type-miss-cached.a-found-type-is-found
  (list (not (eq (dtmc-miss "System.Collections.Generic.List`1") :miss))
        (eq (dtmc-miss "System.Collections.Generic.List") :miss)
        (not (eq (dtmc-miss "System.Collections.Generic.List`1") :miss)))
  (t t t))

(deftest-emitting-only dotnet-type-miss-cached.cleared-cache-searches-again
  (progn
    (dtmc-miss "System.Dtmc.AnotherMissingType")
    (dotnet:clear-type-cache)
    (dotnet:invoke (dotnet:static "System.AppDomain" "CurrentDomain") "add_AssemblyResolve" *dtmc-handler*)
    (unwind-protect
         (progn (setq *dtmc-events* 0)
                (dtmc-miss "System.Dtmc.AnotherMissingType")
                (> *dtmc-events* 0))
      (dotnet:invoke (dotnet:static "System.AppDomain" "CurrentDomain") "remove_AssemblyResolve" *dtmc-handler*)))
  t)
