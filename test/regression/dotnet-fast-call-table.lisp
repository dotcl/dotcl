;;; A plain dotnet:invoke / dotnet:static call (fixnum, float, string, character arguments) whose overload is
;;; already known is answered from a direct-mapped call table keyed by the receiver type, the member name string
;;; and the argument types: after the first calls of a call site, every call is a hit. The counter says how
;;; many were, so the table is shown to be in use; the values are those of the general path.

(defun %dfc-hits () (dotcl::%dotnet-fast-call-hits))

(defun %dfc-append-loop (sb n)
  (dotimes (i n) (dotnet:invoke sb "Append" "ab"))
  (dotnet:invoke sb "Length"))

(defun %dfc-static-loop (n)
  (let ((acc 0))
    (dotimes (i n) (setq acc (+ acc (dotnet:static "System.Math" "Max" i 3))))
    acc))

(deftest-compiled-only dotnet-fast-call-table.instance-calls-hit
  (let ((sb (dotnet:new "System.Text.StringBuilder")))
    (%dfc-append-loop sb 10)
    (let* ((before (%dfc-hits))
           (len (%dfc-append-loop sb 1000))
           (hits (- (%dfc-hits) before)))
      (list len (<= 995 hits 1001))))
  (2020 t))

(deftest-compiled-only dotnet-fast-call-table.static-calls-hit
  (progn
    (%dfc-static-loop 10)
    (let* ((before (%dfc-hits))
           (sum (%dfc-static-loop 1000))
           (hits (- (%dfc-hits) before)))
      (list sum (<= 995 hits 1000))))
  (499506 t))

(deftest-compiled-only dotnet-fast-call-table.void-and-valued-results
  (let ((l (dotnet:new (dotnet:make-generic-type "System.Collections.Generic.List" (list "System.Int32")))))
    (dotimes (i 5) (dotnet:invoke l "Add" i))
    ;; Add returns no value (void), Contains returns one
    (list (multiple-value-list (dotnet:invoke l "Add" 9))
          (multiple-value-list (dotnet:invoke l "Contains" 9))
          (multiple-value-list (dotnet:invoke l "Contains" 99))
          (dotnet:invoke l "Count")))
  (nil (t) (nil) 6))

(deftest-compiled-only dotnet-fast-call-table.different-receiver-types-do-not-share
  (let ((sb (dotnet:new "System.Text.StringBuilder" "abc")))
    (flet ((len (x) (dotnet:invoke x "Length")))
      (dotimes (i 5) (len sb) (len "hello"))
      (list (len sb) (len "hello") (len sb) (len "hi"))))
  (3 5 3 2))
