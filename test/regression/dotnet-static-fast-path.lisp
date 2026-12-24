;;; DOTNET:STATIC with plain arguments takes a cached-method path. Same answers as the
;;; general path at the edges, and no per-call reflection garbage (about 500 bytes before).

(defun %ds-sqrt (x) (dotnet:static "System.Math" "Sqrt" x))
(defun %ds-abs (x) (dotnet:static "System.Math" "Abs" x))
(defun %ds-max (a b) (dotnet:static "System.Math" "Max" a b))
(defun %ds-concat (a b) (dotnet:static "System.String" "Concat" a b))
(defun %ds-parse (s) (dotnet:static "System.Int32" "Parse" s))
(defun %ds-sleep (n) (multiple-value-list (dotnet:static "System.Threading.Thread" "Sleep" n)))

(deftest dotnet-static-fast-path.overloads-by-argument-type
  ;; run each twice: the first call fills the cache, the second takes the fast path
  (flet ((twice (f &rest args) (list (apply f args) (apply f args))))
    (list (twice #'%ds-abs -5)
          (twice #'%ds-abs -5.5d0)
          (twice #'%ds-abs -2.5f0)
          (twice #'%ds-abs -5000000000)
          (twice #'%ds-abs -5)
          (twice #'%ds-max 3 7)
          (twice #'%ds-max 3 7.5d0)
          (twice #'%ds-max 3000000000 1)
          (twice #'%ds-sqrt 2.25d0)
          (twice #'%ds-concat "ab" "cd")
          (twice #'%ds-concat "" "x")))
  ((5 5) (5.5d0 5.5d0) (2.5 2.5) (5000000000 5000000000) (5 5)
   (7 7) (7.5d0 7.5d0) (3000000000 3000000000) (1.5d0 1.5d0)
   ("abcd" "abcd") ("x" "x")))

(deftest dotnet-static-fast-path.void-and-errors
  (list (%ds-sleep 0) (%ds-sleep 0)
        (%ds-parse "42") (%ds-parse "42")
        (handler-case (%ds-parse "no") (error () :error))
        (handler-case (%ds-parse "no") (error () :error))
        (%ds-parse "7"))
  (nil nil 42 42 :error :error 7))

(deftest dotnet-static-fast-path.other-argument-kinds-unchanged
  ;; nil, a ratio, a bignum, a list and a character are marshalled by the general path
  (list (dotnet:static "System.Math" "Max" 1/2 0.25d0)
        (dotnet:static "System.Math" "Max" 1/2 0.25d0)
        (dotnet:static "System.String" "IsNullOrEmpty" nil)
        (dotnet:static "System.String" "IsNullOrEmpty" nil)
        (dotnet:static "System.Char" "IsDigit" #\7)
        (dotnet:static "System.Char" "IsDigit" #\7)
        (dotnet:static "System.Math" "Max" (expt 10 30) 1d0)
        (dotnet:static "System.String" "Join" "," '("a" "b"))
        (dotnet:static "System.String" "Join" "," '("a" "b")))
  (0.5d0 0.5d0 t t t t 1d30 "a,b" "a,b"))

(deftest dotnet-static-fast-path.property-and-field
  (list (dotnet:static "System.Math" "PI") (dotnet:static "System.Math" "PI")
        (dotnet:static "System.Int32" "MaxValue") (dotnet:static "System.Int32" "MaxValue"))
  (#.(float pi 1d0) #.(float pi 1d0) 2147483647 2147483647))

(defun %ds-loop ()
  (let ((x 0d0))
    (dotimes (i 1000) (setq x (%ds-sqrt 2.25d0)))
    x))

(deftest-compiled-only dotnet-static-fast-path.no-reflection-garbage
  (progn (%ds-loop)
         ;; about 500 bytes a call through the general path, about 150 now
         (< (min-allocated-bytes #'%ds-loop) 300000))
  t)
