;;; dotnet:new of a constructor an earlier call with the same type-name string and argument types had chosen is
;;; answered from a direct-mapped table: no type-name lookup, no key built by converting every argument twice, no
;;; copy of the parameter list (DateTime(int, int, int) 328 -> 130 ns). The counter says how many calls were; a
;;; fixnum for a long parameter, a missing optional argument and a conversion that fails take the general
;;; conversion, and the values are those of the general path.

(defun %dfn-hits () (dotcl::%dotnet-fast-new-hits))

(defun %dfn-date-loop (n)
  (let ((r nil)) (dotimes (i n) (setq r (dotnet:new "System.DateTime" 2026 12 10))) r))

(defun %dfn-builder-loop (n)
  (let ((r nil)) (dotimes (i n) (setq r (dotnet:new "System.Text.StringBuilder"))) r))

(deftest-compiled-only dotnet-fast-new.repeated-new-hits
  (progn
    (%dfn-date-loop 5) (%dfn-builder-loop 5)
    (let* ((b0 (%dfn-hits)) (d (%dfn-date-loop 300)) (b1 (%dfn-hits)) (sb (%dfn-builder-loop 300)) (b2 (%dfn-hits)))
      (list (dotnet:invoke d "ToString" "yyyy-MM-dd") (dotnet:invoke sb "Length")
            (<= 295 (- b1 b0) 300) (<= 295 (- b2 b1) 300))))
  ("2026-12-10" 0 t t))

(deftest-compiled-only dotnet-fast-new.conversions-and-defaults
  (progn
    (dotimes (i 4) (dotnet:new "System.TimeSpan" 1000) (dotnet:new "System.Text.StringBuilder" "ab") (dotnet:new "System.Text.StringBuilder" 16))
    (list (dotnet:invoke (dotnet:new "System.TimeSpan" 1000) "Ticks")
          (dotnet:invoke (dotnet:new "System.Text.StringBuilder" "ab") "Length")
          (dotnet:invoke (dotnet:new "System.Text.StringBuilder" 16) "Capacity")
          (dotnet:invoke (dotnet:new "System.Text.StringBuilder" "abc" 32) "Capacity")
          (dotnet:invoke (dotnet:new "System.String" #\a 3) "Length")))
  (1000 2 16 32 3))

(deftest-compiled-only dotnet-fast-new.constructor-exceptions-keep-their-type
  (progn
    (dotimes (i 4) (dotnet:new "System.DateTime" 2026 12 10))
    (handler-case (dotnet:new "System.DateTime" 2026 13 10)
      (error (e) (dotnet:exception-typep e "System.ArgumentOutOfRangeException"))))
  t)
