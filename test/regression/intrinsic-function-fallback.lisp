;;; Every compiler intrinsic needs a way to run under the tree-walk interpreter.
;;;
;;; An intrinsic is an entry in the compiler's form-handler table: the compiler
;;; lowers the call to IL directly and never looks for a function. The
;;; interpreter has no such table, it evaluates the expansion as an ordinary
;;; call, so an intrinsic with no function binding is an "Undefined function"
;;; the moment any macro that expands into it is interpreted. That interpreter is
;;; the ONLY evaluator on an emit-free build, which is what AOT and WebGL ship.
;;;
;;; It has bitten twice: %FIXNUM-GE-OBJECT (added with the DOTIMES counter work,
;;; broke every interpreted DOTIMES) and %GETENV (used by the compiler's own
;;; source). Both were found late, one by CI on another lane's commit, one by
;;; reading, so this checks the whole table at once instead.
;;;
;;; The allowlist below is for intrinsics the interpreter handles by name in
;;; %MINI-EVAL because a function binding cannot work: their arguments are not
;;; evaluable (a literal list of .NET parameter type names, a C# source string),
;;; or they are lowered forms of something the interpreter reaches another way.

(defparameter *ifb-allowed*
  '(;; %MINI-EVAL evaluates it as (1+ x): the int64-fits assertion is a
    ;; compile-time fact, not a runtime one.
    "%DOTIMES-1+"
    ;; %MINI-EVAL delegates it to the MAKE-INSTANCE generic function.
    "%MAKE-INSTANCE-WITH-INITARGS"
    "%MAKE-INSTANCE-DYN"
    ;; Third argument is a literal list of parameter type names; evaluating the
    ;; arguments the ordinary way would try to call it. %MINI-EVAL has a case.
    "%DOTNET-CALL-DIRECT"
    ;; Takes C# source text to splice; there is nothing to call at run time.
    "%INLINE-CS-SPLICED"
    ;; These three appear only in the bodies the compiler generates for the
    ;; entries of a &key function, which it compiles itself; no macro expands
    ;; into them, so the interpreter never meets them.
    "%ABSENT-KEY" "%KEY-ABSENT-P" "%KEY-VALUE" "%CALL-KEY-SHARED"
    ;; The loop a mapping function with a literal lambda opens into. Only the
    ;; compiler's own MAPCAR / SOME / ... handlers make it, and compile it at
    ;; once; no macro expands into it.
    "%MAP-OPEN"
    ;; The COMPILER's FORMAT handler makes these for a literal control string and
    ;; a NIL destination. They are compiled in the same step; no macro expands
    ;; into them, so the interpreter never meets them.
    "%FORMAT-NIL-0" "%FORMAT-NIL-1" "%FORMAT-NIL-2" "%FORMAT-NIL-3"
    "%FORMAT-NIL-4"
    ;; The steps of a MAPHASH opened the same way, made and compiled by the
    ;; compiler's MAPHASH handler only.
    "%HASH-WALK-BEGIN" "%HASH-WALK-NEXT" "%HASH-WALK-KEY" "%HASH-WALK-VALUE"
    "%HASH-WALK-END"
    ;; The %AREF-SET handler wraps a BLOCK stored into an integer array in it and compiles
    ;; it in the same step; no macro expands into it.
    "%CHECKED-LONG"
    ;; The same handler wraps a masked store (LOGAND X MASK) into an octet or word array in it and compiles it
    ;; in the same step; no macro expands into it.
    "%MASKED-LONG"
    ;; COMPILE-TAGBODY wraps the body statements of a counting loop in it and compiles them in the same step
    ;; (the loop variable known to be in a narrower range there); no macro expands into it.
    "%NARROW-INT-RANGE"
    ;; A substituted local function whose body returns from a block the call site hides: the call-site compile
    ;; wraps the substituted form in it and compiles it in the same step; no macro expands into it.
    "%RESTORE-BLOCKS")
  "Intrinsics that must NOT have a function binding, with the reason each.")

(defun %ifb-handler-table ()
  (let ((sym (or (find-symbol "*COMPILE-FORM-HANDLERS*" "DOTCL-INTERNAL")
                 (find-symbol "*COMPILE-FORM-HANDLERS*" "DOTCL.CIL-COMPILER"))))
    (and sym (boundp sym) (symbol-value sym))))

(defun %ifb-unrunnable ()
  "Intrinsic names the interpreter could not call: no function, no allowlist entry."
  (let ((table (%ifb-handler-table))
        (missing '()))
    (when table
      (maphash (lambda (name handler)
                 (declare (ignore handler))
                 (when (and (symbolp name)
                            (plusp (length (symbol-name name)))
                            (char= (char (symbol-name name) 0) #\%)
                            (not (fboundp name))
                            (not (macro-function name))
                            (not (member (symbol-name name) *ifb-allowed* :test #'string=)))
                   (push (symbol-name name) missing)))
               table))
    (sort missing #'string<)))

(deftest intrinsic-function-fallback.all-intrinsics-runnable
  (%ifb-unrunnable)
  nil)

;;; The table has to have been found, or the test above passes vacuously.

(deftest intrinsic-function-fallback.table-is-visible
  (let ((table (%ifb-handler-table)))
    (and table (> (hash-table-count table) 100) t))
  t)

;;; The two that were actually broken, called the way the interpreter would.

(deftest intrinsic-function-fallback.fixnum-ge-object-callable
  (let ((f (or (find-symbol "%FIXNUM-GE-OBJECT" "DOTCL-INTERNAL")
               (find-symbol "%FIXNUM-GE-OBJECT" "DOTCL.CIL-COMPILER"))))
    (list (funcall f 3 2) (funcall f 2 3) (funcall f 2 2)))
  (t nil t))

(deftest intrinsic-function-fallback.getenv-callable
  (let ((f (or (find-symbol "%GETENV" "DOTCL-INTERNAL")
               (find-symbol "%GETENV" "DOTCL.CIL-COMPILER"))))
    (let ((v (funcall f "DOTCL_NO_SUCH_VARIABLE_FOR_TEST")))
      (or (null v) (stringp v))))
  t)

;;; DOTIMES is the expansion that broke: its loop test is an intrinsic. Run it
;;; through EVAL so the interpreter sees it when the suite runs in :interpret.

(deftest intrinsic-function-fallback.dotimes-through-eval
  (eval '(let ((acc 0)) (dotimes (i 5 acc) (setf acc (+ acc i)))))
  10)

;;; A count that does not fit a fixnum still compares correctly: the intrinsic's
;;; whole point is that the limit side stays boxed.

(deftest intrinsic-function-fallback.dotimes-bignum-limit
  (eval '(let ((n 0))
          (dotimes (i (* 1 (expt 2 70)) :done)
            (incf n)
            (when (> n 3) (return :done)))))
  :done)
