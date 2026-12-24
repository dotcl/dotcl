;;; Item A: first-class CLR decimal (LispDecimal): reader/printer, predicates,
;;; exact rational round-trip, tower participation by value, and .NET marshalling.

;; --- reader / printer (1.50m0, scale preserved) ---
(deftest dec-read-print
  (princ-to-string 1.50m0)
  "1.50m0")

(deftest dec-read-string-form
  (princ-to-string 3.14159m0)
  "3.14159m0")

(deftest dec-read-preserves-scale        ; 1.50m keeps its trailing zero
  (princ-to-string 1.500m0)
  "1.500m0")

;; --- predicates / type ---
(deftest dec-decimalp
  (list (dotcl:decimalp 1.5m0) (dotcl:decimalp 1.5) (dotcl:decimalp 3/2))
  (t nil nil))

(deftest dec-number-classification        ; third exactness category
  (list (numberp 1.5m0) (realp 1.5m0) (rationalp 1.5m0) (floatp 1.5m0)
        (typep 1.5m0 'decimal) (typep 1.5m0 'real) (typep 1.5m0 'rational))
  (t t nil nil t t nil))

;; --- exact conversions out ---
(deftest dec-rational-exact
  (list (rational 1.50m0) (rational 100.m0) (rational 0.125m0))
  (3/2 100 1/8))

(deftest dec-float
  (list (float 1.5m0) (float 1.5m0 1d0))
  (1.5 1.5d0))

;; --- tower participates by exact value; standard ops yield standard types (invariant) ---
(deftest dec-equal-by-value               ; = compares value, ignoring scale/type
  (list (= 1.0m0 1) (= 1.50m0 3/2) (= 1.0m0 1.00m0) (= 0.5m0 0.5))
  (t t t t))

(deftest dec-order
  (list (< 1.5m0 1.6m0) (> 2.5m0 1.5m0) (<= 1.0m0 1) (>= 2.0m0 2))
  (t t t t))

(deftest dec-arith-degrades-to-rational   ; standard + never produces a decimal
  (list (+ 1.5m0 1) (* 0.5m0 4) (- 1.5m0) (abs -2.5m0)
        (dotcl:decimalp (+ 1.5m0 1.5m0)))
  (5/2 2 -3/2 5/2 nil))

;; --- eql is representation-sensitive (scale); = is value-based ---
(deftest dec-eql
  (list (eql 1.0m0 1.0m0) (eql 1.0m0 1.00m0) (eql 1.5m0 1.5m0))
  (t nil t))

;; --- .NET interop: decimal-returning/-taking APIs marshal with scale intact ---
(deftest dec-interop-outbound             ; System.Decimal.Parse -> LispDecimal, scale kept
  (let ((d (dotnet:static "System.Decimal" "Parse" "12.750")))
    (list (dotcl:decimalp d) (princ-to-string d) (= d 51/4)))
  (t "12.750m0" t))

(deftest dec-interop-inbound-exact        ; a CL ratio marshals into a decimal param exactly
  (princ-to-string (dotnet:static "System.Decimal" "Multiply" 1/2 4))
  "2.0m0")

(deftest dec-interop-decimal-in-out
  (princ-to-string (dotnet:static "System.Decimal" "Add" 1.25m0 2.25m0))
  "3.50m0")

(deftest dec-interop-precision-error      ; 1/3 is not exactly representable as decimal
  (handler-case (progn (dotnet:static "System.Decimal" "Multiply" 1/3 1) :no-error)
    (error () :precision-error))
  :precision-error)

;; --- Item C: declared-scope native System.Decimal arithmetic (scale preserved) ---
;; In a (declare (type dotcl:decimal ...)) scope, +,-,*,/ compile to System.Decimal ops and
;; keep scale, where the undeclared tower path degrades a decimal to its rational value.

(defun %dec-sum (x y) (declare (type dotcl:decimal x y)) (+ x y))
(defun %dec-diff (x y) (declare (type dotcl:decimal x y)) (- x y))
(defun %dec-mul (x y) (declare (type dotcl:decimal x y)) (* x y))
(defun %dec-neg (x) (declare (type dotcl:decimal x)) (- x))
(defun %dec-chain (x y z) (declare (type dotcl:decimal x y z)) (+ (* x y) z))

;;; Two groups below are DEFTEST-COMPILED-ONLY.
;;;
;;; The declared-scope tests assert that a DECLARE / THE of type DOTCL:DECIMAL
;;; makes arithmetic stay in the native decimal representation. Choosing that
;;; representation is a compile-time decision driven by the declaration; with no
;;; compiler the values degrade to the standard rational tower, which is the
;;; documented behaviour of an undeclared expression rather than a wrong answer.
;;;
;;; The mixing guards assert a PROGRAM-ERROR the COMPILER emits when a declared
;;; decimal meets a statically float-typed value. A tree-walk evaluator has no
;;; compile phase to diagnose from.

(deftest-compiled-only dec-decl-add-preserves-scale
  (let ((r (%dec-sum 1.50m0 2.25m0)))
    (list (dotcl:decimalp r) (princ-to-string r)))
  (t "3.75m0"))

(deftest-compiled-only dec-decl-sub
  (princ-to-string (%dec-diff 5.00m0 1.25m0))
  "3.75m0")

(deftest-compiled-only dec-decl-mul
  (princ-to-string (%dec-mul 1.5m0 2.m0))
  "3.0m0")

(deftest-compiled-only dec-decl-neg
  (princ-to-string (%dec-neg 3.14m0))
  "-3.14m0")

(deftest-compiled-only dec-decl-chain               ; (+ (* x y) z), all native decimal
  (princ-to-string (%dec-chain 1.5m0 2.0m0 0.25m0))
  "3.25m0")

;; let-bound decimal locals get the same native path
(deftest-compiled-only dec-decl-let
  (let ((r (let ((a 1.50m0) (b 2.25m0))
             (declare (type dotcl:decimal a b))
             (+ a b))))
    (list (dotcl:decimalp r) (princ-to-string r)))
  (t "3.75m0"))

;; (the dotcl:decimal E) is a "strong" trigger: native decimal arithmetic even without a
;; declared local. Bare-literal arithmetic (dec-arith-degrades-to-rational) stays on
;; the standard tower: only a declared decimal / (the decimal) opts into native ops.
(deftest-compiled-only dec-the-triggers-native
  (princ-to-string (+ (the dotcl:decimal 1.50m0) (the dotcl:decimal 2.25m0)))
  "3.75m0")

(deftest dec-bare-literal-degrades      ; no declaration -> standard tower (invariant #1)
  (list (dotcl:decimalp (+ 1.50m0 2.25m0)) (- 1.5m0))
  (nil -3/2))

;; --- declared-scope mixing guard: decimal + float requires explicit coerce ---
;; A binary op mixing a declared/`the` decimal with a statically float-typed value
;; has no lossless meaning (.NET forbids implicit decimal<->double); the compiler
;; emits a program-error so the mix cannot silently widen to double. An explicit
;; coerce ((rational d) / (float d)) dissolves it.

(defun %dec-mix (x y) (declare (type dotcl:decimal x) (type double-float y)) (+ x y))
(deftest-compiled-only dec-mix-float-errors
  (handler-case (progn (%dec-mix 1.5m0 2.0d0) :no-error)
    (program-error () :mix-error))
  :mix-error)

(defun %dec-mix-single (x y) (declare (type dotcl:decimal x) (type single-float y)) (* x y))
(deftest-compiled-only dec-mix-single-errors
  (handler-case (progn (%dec-mix-single 2.0m0 3.0) :no-error)
    (program-error () :mix-error))
  :mix-error)

;; explicit rational coerce -> standard tower (double contagion), no error
(defun %dec-mix-coerce (x y) (declare (type dotcl:decimal x) (type double-float y)) (+ (rational x) y))
(deftest dec-mix-coerce-dissolves
  (%dec-mix-coerce 1.5m0 2.0d0)
  3.5d0)

;; decimal + integer literal is NOT a float mix -> stays on the standard tower (rational),
;; no error (only decimal<->float is guarded)
(defun %dec-plus-int (x) (declare (type dotcl:decimal x)) (+ x 1))
(deftest dec-plus-int-no-error
  (%dec-plus-int 1.5m0)
  5/2)

;; --- coerce INTO decimal ---
(deftest dec-coerce-integer               ; integer -> exact decimal
  (let ((d (coerce 1 'dotcl:decimal)))
    (list (dotcl:decimalp d) (princ-to-string d)))
  (t "1.m0"))

(deftest dec-coerce-bignum-in-range
  (princ-to-string (coerce 1000000000000000000000000000 'dotcl:decimal))
  "1000000000000000000000000000.m0")

(deftest dec-coerce-ratio-exact           ; 2/5-smooth denominators -> exact, minimal scale
  (mapcar (lambda (r) (princ-to-string (coerce r 'dotcl:decimal)))
          '(1/2 3/4 1/8 1/5))
  ("0.5m0" "0.75m0" "0.125m0" "0.2m0"))

(deftest dec-coerce-float-escape          ; float is the explicit escape out of the mix ban
  (list (princ-to-string (coerce 1.5d0 'dotcl:decimal))
        (princ-to-string (coerce 1.5f0 'dotcl:decimal)))
  ("1.5m0" "1.5m0"))

(deftest dec-coerce-decimal-idempotent    ; already a decimal -> returned as-is, scale kept
  (princ-to-string (coerce 2.50m0 'dotcl:decimal))
  "2.50m0")

(deftest dec-coerce-nonrepresentable-signals  ; 1/3 denominator has factor 3 -> error, no rounding
  (handler-case (progn (coerce 1/3 'dotcl:decimal) :no-error)
    (error () :signalled))
  :signalled)

(deftest dec-coerce-result-typep          ; unqualified 'decimal resolves too
  (typep (coerce 7 'decimal) 'dotcl:decimal)
  t)

;;; --- native decimal slots (scope 4) ---
;;; A declared-decimal, non-captured lexical with a decimal-typed init gets a slot
;;; holding a raw System.Decimal. Arithmetic then runs without the get_Value/newobj
;;; pair per operation, and the box only reappears when the value crosses back into
;;; generic code. Values and scale must be exactly what the boxed path produced.

(defun %dec-native-sum (n)
  (declare (fixnum n))
  (let ((acc 0.00m0))
    (declare (type dotcl:decimal acc))
    (dotimes (i n acc)
      (setq acc (+ acc 1.25m0)))))

(deftest-compiled-only dec-native-slot-accumulates
  (princ-to-string (%dec-native-sum 4))
  "5.00m0")

;; The slot's value read generically is a first-class decimal again.
(deftest-compiled-only dec-native-slot-boxes-on-generic-read
  (let ((r (%dec-native-sum 2)))
    (list (dotcl:decimalp r) (princ-to-string r)))
  (t "2.50m0"))

;; let* bindings get the same treatment when their inits are decimals themselves.
(deftest-compiled-only dec-native-slot-let*
  (let* ((a 1.50m0)
         (b 0.25m0))
    (declare (type dotcl:decimal a b))
    (princ-to-string (+ a b)))
  "1.75m0")

;; This was the known gap, pinned here so it could not change silently: a LET*
;; sibling init did not see this form's declarations, so (+ a 0.25m0) was
;; undeclared arithmetic and degraded to a rational on the standard tower.
;;
;; The gap is closed. A binding type declaration in a LET* body applies from the
;; binding it names onwards, so B's init sees A declared DECIMAL and the addition
;; stays on the decimal tower. The assertion is kept -- pointing the other way --
;; because the degraded answer would be just as silent coming back. It is
;; emitting-only: the interpreter does not have a native decimal slot, so the
;; representation this test pins does not exist there.
(deftest-emitting-only dec-native-slot-let*-sibling-init-stays-decimal
  (let* ((a 1.50m0)
         (b (+ a 0.25m0)))
    (declare (type dotcl:decimal a b))
    (list (dotcl:decimalp b) (princ-to-string b)))
  (t "1.75m0"))

;; A captured variable keeps the boxed slot (env capture stores an object), so the
;; closure and the body still agree on the value.
(deftest dec-native-slot-captured-stays-boxed
  (let ((x 2.50m0))
    (declare (type dotcl:decimal x))
    (let ((peek (lambda () x)))
      (list (princ-to-string x) (princ-to-string (funcall peek)))))
  ("2.50m0" "2.50m0"))

;; Mixing with a float in a declared scope is still a compile-time error; the
;; native slot does not open a back door around the guard. Compiled-only: the
;; guard lives in the compiler, so the interpreter reaches the generic + instead.
(deftest-compiled-only dec-native-slot-mix-still-errors
  (handler-case
      (progn (eval '(let ((d 1.5m0))
                      (declare (type dotcl:decimal d))
                      (+ d 2.0d0)))
             :no-error)
    (program-error () :mix-error))
  :mix-error)
