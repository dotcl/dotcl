;;; A static call of a method generic over IEnumerable<T> with a value-type array (Enumerable.Count(int[]),
;;; String.Join(",", int[])) used to look through the type's methods and close the generic one on every call
;;; (4.8 us). The closed method is kept for the type, name, argument count, array position and element type, and
;;; the call is answered ahead of the general static path (646 ns). The counter says how many calls were.

(defun %dge-hits () (dotcl::%dotnet-generic-enumerable-hits))

(defun %dge-count-loop (arr n)
  (let ((r nil)) (dotimes (i n) (setq r (dotnet:static "System.Linq.Enumerable" "Count" arr))) r))

(defun %dge-join-loop (arr n)
  (let ((r nil)) (dotimes (i n) (setq r (dotnet:static "System.String" "Join" "-" arr))) r))

(deftest-compiled-only dotnet-generic-enumerable-cache.repeated-calls-hit
  (let ((ints (dotnet:new-array "System.Int32" 3 1 4 1 5)) (longs (dotnet:new-array "System.Int64" 7 8)))
    (%dge-count-loop ints 5) (%dge-join-loop ints 5) (%dge-count-loop longs 5)
    (let* ((b0 (%dge-hits)) (c (%dge-count-loop ints 300)) (b1 (%dge-hits))
           (j (%dge-join-loop ints 300)) (b2 (%dge-hits)) (c2 (%dge-count-loop longs 300)) (b3 (%dge-hits)))
      (list c j c2 (<= 295 (- b1 b0) 300) (<= 295 (- b2 b1) 300) (<= 295 (- b3 b2) 300))))
  (5 "3-1-4-1-5" 2 t t t))

(deftest-compiled-only dotnet-generic-enumerable-cache.element-types-and-other-calls-stay-apart
  (let ((ints (dotnet:new-array "System.Int32" 3 1 4)) (dbls (dotnet:new-array "System.Double" 1.5d0 2.5d0)))
    (dotimes (i 4)
      (dotnet:static "System.Linq.Enumerable" "Max" ints) (dotnet:static "System.Linq.Enumerable" "Max" dbls))
    (list (dotnet:static "System.Linq.Enumerable" "Max" ints)
          (dotnet:static "System.Linq.Enumerable" "Max" dbls)
          (dotnet:static "System.Linq.Enumerable" "Sum" ints)
          (dotnet:static "System.Linq.Enumerable" "Count" (dotnet:new-array "System.String" "a" "b"))))
  (4 2.5d0 8 2))
