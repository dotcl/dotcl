;;; A generic method reached by inferring its type arguments (dotnet:static "Task" "FromResult" x),
;;; or by naming them (dotnet:static-generic), is looked up from a cache after the first call, as
;;; it was found, with the same answers: overloads that differ in one argument type, enums and
;;; structs, a NIL argument (never cached), and a failing call (the error stays an error).
;;; Each call is made twice: the first fills the cache, the second reads it.

(defun %gc-from-result (x)
  (let ((r (dotnet:invoke (dotnet:static "System.Threading.Tasks.Task" "FromResult" x) "Result")))
    (if (or (integerp r) (stringp r)) r (dotnet:invoke r "ToString"))))
(defun %gc-empty (ty) (dotnet:invoke (dotnet:static-generic "System.Array" "Empty" (list ty)) "Length"))
(defun %gc-deserialize (ty s)
  (dotnet:static-generic "System.Text.Json.JsonSerializer" "Deserialize" (list ty) s))

(deftest dotnet-generic-call-cache.inferred-type-argument
  (flet ((twice (x) (list (%gc-from-result x) (%gc-from-result x))))
    (list (twice 5) (twice "s") 
          (twice (dotnet:static "System.DayOfWeek" "Monday"))
          (twice (dotnet:static "System.Guid" "Empty"))))
  ((5 5) ("s" "s") ("Monday" "Monday")
   ("00000000-0000-0000-0000-000000000000" "00000000-0000-0000-0000-000000000000")))

(deftest dotnet-generic-call-cache.nil-argument-is-not-cached
  ;; NIL cannot give a type argument, with or without a cache entry for other arguments
  (flet ((try () (handler-case (%gc-from-result nil) (error () :error))))
    (list (try) (try) (%gc-from-result 7) (try)))
  (:error :error 7 :error))

(deftest dotnet-generic-call-cache.named-type-arguments
  (list (%gc-empty "System.Int32") (%gc-empty "System.Int32")
        (%gc-empty "System.String") (%gc-empty "System.String")
        (%gc-deserialize "System.Int32" "42") (%gc-deserialize "System.Int32" "42")
        (%gc-deserialize "System.String" "\"x\"") (%gc-deserialize "System.String" "\"x\"")
        (handler-case (%gc-deserialize "System.Int32" "oops") (error () :error))
        (handler-case (%gc-deserialize "System.Int32" "oops") (error () :error))
        (%gc-deserialize "System.Int32" "7"))
  (0 0 0 0 42 42 "x" "x" :error :error 7))

(deftest dotnet-generic-call-cache.method-error-stays-an-error
  (flet ((bad () (handler-case (dotnet:static "System.Threading.Tasks.Task" "FromResult" 1 2) (error () :error))))
    (list (bad) (bad)))
  (:error :error))

(defun %gc-loop ()
  (dotimes (i 200) (%gc-from-result 5)))

(deftest-compiled-only dotnet-generic-call-cache.no-reflection-garbage
  (progn (%gc-loop)
         ;; about 14 microseconds and 12 KB a call before; the loop has 200 calls
         (< (min-allocated-bytes #'%gc-loop) 400000))
  t)
