;;; DOTNET:%FFI-CALL-PTR finds what depends on the argument type list and the return type (the parsed
;;; types, the call plan, the emitted stub) from a cache keyed by the list's identity, checked element
;;; by element. Same answers as parsing the keywords on every call: more than one return type for one
;;; list, a list that is changed between calls, an argument count that does not fit, and a variadic call.
;;; Every call is made more than once: the first fills the cache.

(defun %fc-ptr (name) (dotnet:find-symbol-any name))

(deftest-emitting-only ffi-call-ptr-cache.repeated-calls
  (let ((abs (%fc-ptr "abs")) (labs (%fc-ptr "labs")))
    (if (and abs labs)
        (list (dotnet:%ffi-call-ptr abs '(:int32) :int32 -5)
              (dotnet:%ffi-call-ptr abs '(:int32) :int32 -6)
              (dotnet:%ffi-call-ptr labs '(:int64) :int64 -7)
              (dotnet:%ffi-call-ptr labs '(:int64) :int64 -8)
              (let ((types '(:int32))) (list (dotnet:%ffi-call-ptr abs types :int32 -1)
                                             (dotnet:%ffi-call-ptr abs types :int32 -2)))
              (let ((types (list :int32)))
                (list (dotnet:%ffi-call-ptr abs types :int32 -3)
                      (progn (setf (car types) :int64)
                             (dotnet:%ffi-call-ptr labs types :int64 -4))
                      (dotnet:%ffi-call-ptr labs types :int64 -9))))
        :no-libc))
  (5 6 7 8 (1 2) (3 4 9)))

(deftest-emitting-only ffi-call-ptr-cache.one-list-two-return-types
  (let ((getpid (%fc-ptr "getpid")))
    (if getpid
        (let ((a (dotnet:%ffi-call-ptr getpid '() :int32))
              (b (dotnet:%ffi-call-ptr getpid '() :int64))
              (c (dotnet:%ffi-call-ptr getpid '() :int32))
              (d (dotnet:%ffi-call-ptr getpid '() :int64)))
          (list (and (integerp a) (plusp a)) (= a b) (= a c) (= b d)))
        (list t t t t)))
  (t t t t))

(deftest-emitting-only ffi-call-ptr-cache.wrong-argument-count-is-still-an-error
  (let ((abs (%fc-ptr "abs")))
    (if abs
        (flet ((bad () (handler-case (dotnet:%ffi-call-ptr abs '(:int32) :int32 1 2) (error () :error))))
          (list (dotnet:%ffi-call-ptr abs '(:int32) :int32 -1) (bad) (bad)
                (dotnet:%ffi-call-ptr abs '(:int32) :int32 -2)))
        (list 1 :error :error 2)))
  (1 :error :error 2))

(defun %fc-loop (abs)
  (dotimes (i 1000) (dotnet:%ffi-call-ptr abs '(:int32) :int32 -5)))

(deftest-compiled-only ffi-call-ptr-cache.no-per-call-parsing
  (let ((abs (%fc-ptr "abs")))
    (if abs
        (progn (%fc-loop abs)
               ;; about 870 bytes a call before (types parsed, a signature string built, a LINQ copy), about 200 now
               (< (min-allocated-bytes (lambda () (%fc-loop abs))) 450000))
        t))
  t)

;;; A call site that builds its type list at call time (cffi's :long / :int64 does, because the size of
;;; C long is decided when the fasl runs) passes a new list on every call. The cache must find it by the
;;; keywords in it, not by the identity of the list: no new stub, no signature string per call.
(defun %fc-fresh-loop (labs)
  (dotimes (i 1000) (dotnet:%ffi-call-ptr labs (list :int64) :int64 -5)))

(deftest-compiled-only ffi-call-ptr-cache.fresh-type-list-per-call
  (let ((labs (%fc-ptr "labs")))
    (if labs
        (progn (%fc-fresh-loop labs)
               ;; about 2600 bytes a call while every call parsed again and built a stub, about 250 now
               (< (min-allocated-bytes (lambda () (%fc-fresh-loop labs))) 500000))
        t))
  t)

(deftest-emitting-only ffi-call-ptr-cache.fresh-type-list-answers
  (let ((labs (%fc-ptr "labs")))
    (if labs
        (list (dotnet:%ffi-call-ptr labs (list :int64) :int64 -5)
              (dotnet:%ffi-call-ptr labs (list :int64) :int64 -6)
              (dotnet:%ffi-call-ptr labs (list :int64) :int32 -7)
              (dotnet:%ffi-call-ptr labs (list :int64) :int64 -8))
        (list 5 6 7 8)))
  (5 6 7 8))
