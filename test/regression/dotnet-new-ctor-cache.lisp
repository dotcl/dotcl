;;; dotnet:new with plain arguments reads the constructor it chose the first time from a cache.
;;; Same answers: overloads that differ in the argument type (StringBuilder int / string), a struct
;;; (DateTime), a constructor that throws, a NIL argument (never cached), no arguments, and a type
;;; whose parameterless constructor is missing.  Each is made twice: the first call fills the
;;; cache, the second reads it.

(defun %nc-sb-capacity (x) (dotnet:invoke (dotnet:new "System.Text.StringBuilder" x) "Capacity"))
(defun %nc-sb-text (x) (dotnet:invoke (dotnet:invoke (dotnet:new "System.Text.StringBuilder" x) "ToString") "ToString"))
(defun %nc-sb () (dotnet:invoke (dotnet:invoke (dotnet:new "System.Text.StringBuilder") "Append" "x") "ToString"))

(deftest dotnet-new-ctor-cache.overloads-by-argument-type
  (list (%nc-sb-capacity 64) (%nc-sb-capacity 64)
        (%nc-sb-text "abc") (%nc-sb-text "abc")
        (%nc-sb-capacity 128)
        (%nc-sb) (%nc-sb))
  (64 64 "abc" "abc" 128 "x" "x"))

(deftest dotnet-new-ctor-cache.struct-and-several-arguments
  (flet ((date () (dotnet:invoke (dotnet:new "System.DateTime" 2020 3 4) "ToString" "yyyy-MM-dd")))
    (list (date) (date)
          (dotnet:invoke (dotnet:new "System.Guid" "00000000-0000-0000-0000-000000000001") "ToString")
          (dotnet:invoke (dotnet:new "System.Guid" "00000000-0000-0000-0000-000000000001") "ToString")))
  ("2020-03-04" "2020-03-04"
   "00000000-0000-0000-0000-000000000001" "00000000-0000-0000-0000-000000000001"))

(deftest dotnet-new-ctor-cache.constructor-that-throws
  (flet ((bad () (handler-case (dotnet:new "System.IO.MemoryStream" -1) (error () :error))))
    (list (bad) (bad) (dotnet:invoke (dotnet:new "System.IO.MemoryStream" 8) "Capacity") (bad)))
  (:error :error 8 :error))

(deftest dotnet-new-ctor-cache.nil-argument-and-wrong-types
  (flet ((no-nil () (handler-case (dotnet:new "System.Uri" nil) (error () :error)))
         (bad-uri () (handler-case (dotnet:new "System.Uri" "not a uri") (error () :error))))
    (list (no-nil) (no-nil) (bad-uri) (bad-uri)
          (dotnet:invoke (dotnet:new "System.Uri" "http://a/b") "Host")
          (dotnet:invoke (dotnet:new "System.Uri" "http://a/b") "Host")))
  (:error :error :error :error "a" "a"))

(deftest dotnet-new-ctor-cache.no-parameterless-constructor
  (flet ((bad () (handler-case (dotnet:new "System.Uri") (error () :error))))
    (list (bad) (bad)))
  (:error :error))

(defun %nc-loop ()
  (dotimes (i 200) (dotnet:new "System.Uri" "http://a/b")))

(deftest-compiled-only dotnet-new-ctor-cache.no-reflection-garbage
  (progn (%nc-loop)
         ;; about 1.7 KB a call before, about 300 B now
         (< (min-allocated-bytes #'%nc-loop) 200000))
  t)
