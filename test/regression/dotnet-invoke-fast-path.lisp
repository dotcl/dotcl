;;; DOTNET:INVOKE of an instance member with plain arguments (or none) takes a cached-method
;;; path once the overload is known. Same answers as the general path at the edges, and
;;; far less garbage per call (about 400 bytes for a property read, 550 for a call with
;;; an argument, before).

(defun %di-new-sb () (identity (dotnet:new "System.Text.StringBuilder")))
(defun %di-new-list () (identity (dotnet:new "System.Collections.Generic.List`1[[System.Int32]]")))
(defun %di-append (sb x) (dotnet:invoke sb "Append" x))
(defun %di-length (sb) (dotnet:invoke sb "Length"))
(defun %di-to-string (o) (dotnet:invoke o "ToString"))
(defun %di-item (l i) (dotnet:invoke l "Item" i))
(defun %di-add (l x) (multiple-value-list (dotnet:invoke l "Add" x)))
(defun %di-upper (s) (dotnet:invoke s "ToUpper"))

(deftest dotnet-invoke-fast-path.calls-and-properties
  ;; each twice: the first call fills the cache, the second takes the fast path
  (let ((sb (%di-new-sb)))
    (list (%di-length sb) (%di-length sb)
          (%di-to-string (%di-append sb "ab")) (%di-to-string (%di-append sb 5))
          (%di-length sb) (%di-length sb)
          (%di-to-string (%di-append sb 2.5d0)) (%di-to-string (%di-append sb 2.5d0))))
  (0 0 "ab" "ab5" 3 3 "ab52.5" "ab52.52.5"))

(deftest dotnet-invoke-fast-path.void-and-indexer
  (let ((l (%di-new-list)))
    (list (%di-add l 10) (%di-add l 20)
          (%di-item l 1) (%di-item l 1) (%di-item l 0)
          (handler-case (%di-item l 5) (error () :error))
          (handler-case (%di-item l 5) (error () :error))
          (%di-item l 1)))
  (nil nil 20 20 10 :error :error 20))

(deftest dotnet-invoke-fast-path.other-receivers-and-arguments
  (list (%di-upper "abc") (%di-upper "abc")
        (%di-to-string 42) (%di-to-string 42)
        (%di-to-string #\a) (%di-to-string #\a)
        (%di-length (dotnet:invoke (dotnet:new "System.Text.StringBuilder") "Append" nil))
        (let ((sb (%di-new-sb))) (dotnet:invoke sb "Append" "x") (dotnet:invoke sb "Append" "x") (%di-to-string sb)))
  ("ABC" "ABC" "42" "42" "a" "a" 0 "xx"))

(defun %di-loop (sb)
  (let ((n 0))
    (dotimes (i 1000) (setq n (%di-length sb)))
    n))

(deftest-compiled-only dotnet-invoke-fast-path.no-reflection-garbage
  (let ((sb (%di-new-sb)))
    (%di-loop sb)
    ;; about 400 bytes a call through the general path, about 100 now
    (< (min-allocated-bytes (lambda () (%di-loop sb))) 200000))
  t)

;;; (setf (dotnet:invoke obj "Prop" ...) value) takes the same cached path for a property setter.

(defun %di-set-capacity (sb n) (setf (dotnet:invoke sb "Capacity") n))
(defun %di-set-item (l i v) (setf (dotnet:invoke l "Item" i) v))
(defun %di-capacity (sb) (dotnet:invoke sb "Capacity"))

(deftest dotnet-invoke-fast-path.property-setter
  (let ((sb (%di-new-sb)) (l (%di-new-list)))
    (dotnet:invoke l "Add" 1)
    (list (%di-set-capacity sb 64) (%di-capacity sb)
          (%di-set-capacity sb 128) (%di-capacity sb)
          (%di-set-item l 0 9) (%di-set-item l 0 11) (%di-item l 0)
          (handler-case (%di-set-capacity sb "no") (error () :error))
          (handler-case (%di-set-capacity sb "no") (error () :error))
          (handler-case (%di-set-item l 5 1) (error () :error))
          (handler-case (%di-set-item l 5 1) (error () :error))))
  (64 64 128 128 9 11 11 :error :error :error :error))

(defun %di-set-loop (sb)
  (dotimes (i 1000) (%di-set-capacity sb 64)))

(deftest-compiled-only dotnet-invoke-fast-path.setter-no-reflection-garbage
  (let ((sb (%di-new-sb)))
    (%di-set-loop sb)
    ;; about 580 bytes a call through InvokeMember, about 100 now
    (< (min-allocated-bytes (lambda () (%di-set-loop sb))) 300000))
  t)

;;; A wrapped .NET object, a character or T as an argument takes the cached path too.

(defun %di-equals (a b) (dotnet:invoke a "Equals" b))
(defun %di-same (a b) (dotnet:static "System.Object" "ReferenceEquals" a b))
(defun %di-digit (c) (dotnet:static "System.Char" "IsDigit" c))

(deftest dotnet-invoke-fast-path.object-arguments
  (let ((a (identity (dotnet:new "System.IO.MemoryStream"))) (b (identity (dotnet:new "System.IO.MemoryStream"))))
    (list (%di-equals a a) (%di-equals a a) (%di-equals a b) (%di-equals a b)
          (%di-same a a) (%di-same a a) (%di-same a b) (%di-same a b)
          (%di-digit #\7) (%di-digit #\7) (%di-digit #\x) (%di-digit #\x)))
  (t t nil nil t t nil nil t t nil nil))

(defun %di-equals-loop (a)
  (dotimes (i 1000) (%di-equals a a)))

(deftest-compiled-only dotnet-invoke-fast-path.object-argument-no-reflection-garbage
  (let ((a (identity (dotnet:new "System.IO.MemoryStream"))))
    (%di-equals-loop a)
    ;; about 530 bytes a call through the general path, about 100 now
    (< (min-allocated-bytes (lambda () (%di-equals-loop a))) 300000))
  t)

;; five arguments: the scratch table of argument types has a slot for each count
(defun %di-five (enc arr) (dotnet:invoke enc "GetBytes" "abc" 0 3 arr 0))

(deftest dotnet-invoke-fast-path.five-arguments
  (let ((enc (dotnet:static "System.Text.Encoding" "ASCII"))
        (arr (dotnet:static "System.Array" "CreateInstance" (dotnet:resolve-type "System.Byte") 8)))
    (list (%di-five enc arr) (%di-five enc arr) (%di-five enc arr)))
  (3 3 3))
