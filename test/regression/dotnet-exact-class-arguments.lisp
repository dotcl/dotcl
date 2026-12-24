;;; The plain fast paths of dotnet:invoke / dotnet:static convert a string or a fixnum argument by an exact class
;;; test (a string is its .NET string, a fixnum an int, or a long when it does not fit an int) instead of the
;;; general conversion switch, whose first tests are calls into the runtime's cast helper. The counter says how
;;; many arguments took that path; a character, a float and a wrapped object take the general one, and the values
;;; are the same either way.

(defun %dea-hits () (dotcl::%dotnet-exact-arg-hits))

(defun %dea-append-loop (sb n)
  (dotimes (i n) (dotnet:invoke sb "Append" "ab"))
  (dotnet:invoke sb "Length"))

(defun %dea-max-loop (n)
  (let ((acc 0))
    (dotimes (i n) (setq acc (max acc (dotnet:static "System.Math" "Max" i 3))))
    acc))

(deftest-compiled-only dotnet-exact-class-arguments.strings-and-fixnums-take-the-exact-path
  (let ((sb (dotnet:new "System.Text.StringBuilder")))
    (%dea-append-loop sb 10) (%dea-max-loop 10)
    (let* ((b1 (%dea-hits)) (len (%dea-append-loop sb 500)) (b2 (%dea-hits))
           (m (%dea-max-loop 500)) (b3 (%dea-hits)))
      (list len m (<= 495 (- b2 b1) 500) (<= 990 (- b3 b2) 1000))))
  (1020 499 t t))

(deftest-compiled-only dotnet-exact-class-arguments.other-arguments-and-values
  (let ((sb (dotnet:new "System.Text.StringBuilder")) (before (%dea-hits)))
    (dotnet:invoke sb "Append" #\x)
    (dotnet:invoke sb "Append" 1.5d0)
    (list (dotnet:invoke sb "ToString")
          (= before (%dea-hits))
          (dotnet:static "System.Math" "Max" (expt 2 40) 3)
          (dotnet:static "System.Math" "Max" -5 -7)
          (dotnet:invoke "abc" "Substring" 1 1)))
  ("x1.5" t 1099511627776 -5 "b"))
