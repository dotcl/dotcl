;;; A class made with ENSURE-CLASS under an uninterned name (a GENSYM, as an editor makes one for each
;;; buffer's set of modes) is findable only through that symbol object. The class table holds such an
;;; entry weakly on the symbol, so a class nobody refers to any more is collected: with a plain table
;;; every one was kept for ever, and the registry scan behind CLASS-DIRECT-SUBCLASSES grew with them.

(defclass cunc-base () ())

(defun cunc-settle ()
  (dotimes (k 4)
    (dotnet:static "System.GC" "Collect")
    (dotnet:static "System.GC" "WaitForPendingFinalizers")))

(deftest-emitting-only class-uninterned-name-collectable.dropped-classes-are-collected
  (let* ((base (find-class 'cunc-base))
         (kept-name (gensym "KEPT-"))
         (kept (dotcl-mop:ensure-class kept-name :direct-superclasses (list base))))
    (dotimes (i 2000)
      (dotcl-mop:ensure-class (gensym "DROPPED-") :direct-superclasses (list base)))
    (cunc-settle)
    (list (eq (find-class kept-name nil) kept)
          (and (member kept (dotcl-mop:class-direct-subclasses base)) t)
          (< (length (dotcl-mop:class-direct-subclasses base)) 200)))
  (t t t))
