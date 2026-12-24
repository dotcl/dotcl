;;; A call of a method the plain overload cache cannot hold (a params method in its expanded form, a method
;;; whose optional parameters were left out) was bound by the reflection binder on every call (Split 1.6 us,
;;; String.Format 9.9 us). The binder now picks the method once per argument-type shape and the plan (how to
;;; pack the params, which defaults to fill in) is kept; the counter says how many calls used a plan. The
;;; values are those of the binder.

(defun %dbp-hits () (dotcl::%dotnet-bound-plan-hits))

(defun %dbp-split (n)
  (let ((r nil)) (dotimes (i n) (setq r (dotnet:invoke "a,b,c" "Split" #\,))) (coerce r 'list)))

(defun %dbp-format (n)
  (let ((r nil)) (dotimes (i n) (setq r (dotnet:static "System.String" "Format" "{0}-{1}-{2}" "a" 1 2.5d0))) r))

(defun %dbp-combine (n)
  (let ((r nil)) (dotimes (i n) (setq r (dotnet:static "System.IO.Path" "Combine" "a" "b" "c" "d" "e"))) (substitute #\/ #\\ r)))

(deftest-compiled-only dotnet-bound-plan.params-expanded-calls-use-a-plan
  (progn
    (%dbp-split 5) (%dbp-format 5) (%dbp-combine 5)
    (let ((before (%dbp-hits)))
      (let ((a (%dbp-split 300)) (b (%dbp-format 300)) (c (%dbp-combine 300)))
        (list a b c (<= 895 (- (%dbp-hits) before) 900)))))
  (("a" "b" "c") "a-1-2.5" "a/b/c/d/e" t))

(deftest-compiled-only dotnet-bound-plan.same-method-different-argument-types
  (list (dotnet:static "System.String" "Format" "{0}" 1)
        (dotnet:static "System.String" "Format" "{0}" "x")
        (dotnet:static "System.String" "Format" "{0}{1}" "x" #\y)
        (dotnet:static "System.String" "Concat" "a" "b" "c" "d" "e")
        (coerce (dotnet:invoke "a b" "Split" #\Space) (quote list))
        (dotnet:invoke "x" "PadLeft" 3))
  ("1" "x" "xy" "abcde" ("a" "b") "  x"))

(deftest-compiled-only dotnet-bound-plan.errors-keep-their-type
  (dotimes (i 3)
    (handler-case (dotnet:static "System.String" "Format" "{0} {5}" 1)
      (error (e) (unless (dotnet:exception-typep e "System.FormatException") (error "wrong type")))))
  nil)

;;; A call that gives every parameter, ranked among same-arity overloads (Marshal.ReadIntPtr takes an IntPtr or an
;;; object), is not planned: the general path picks the overload with the declared parameter types in mind.
(deftest-compiled-only dotnet-bound-plan.all-parameters-given-is-not-planned
  (let* ((m "System.Runtime.InteropServices.Marshal")
         (arr (dotnet:static m "AllocHGlobal" 16))
         (p (dotnet:static m "StringToHGlobalAnsi" "hi")))
    (unwind-protect
         (progn
           (dotnet:static m "WriteIntPtr" arr 0 p)
           (let ((before (%dbp-hits)))
             (dotimes (i 20) (dotnet:static m "ReadIntPtr" arr 0))
             (list (= (dotnet:static m "ReadIntPtr" arr 0) p)
                   (dotnet:static m "PtrToStringAnsi" (dotnet:static m "ReadIntPtr" arr 0))
                   (= before (%dbp-hits)))))
      (dotnet:static m "FreeHGlobal" p)
      (dotnet:static m "FreeHGlobal" arr)))
  (t "hi" t))
