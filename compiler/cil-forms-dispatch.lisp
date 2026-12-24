;;; cil-forms-dispatch.lisp: aref / typep / declaim / inline-cs / map forms, compile-form handler registrations
;;; Part of the CIL compiler (A2 instruction list architecture)

(in-package :dotcl.cil-compiler)

;;; ============================================================
;;; compile-form handler registrations
;;; Must be after all compile-* helpers are defined (the cil-compiler*.lisp
;;; and cil-forms*.lisp files).  Populates *compile-form-handlers* for O(1) dispatch.
;;; ============================================================

(defun compile-value-arg (arg)
  "Compile ARG as a known-function intrinsic argument: never in tail position (the
   consuming intrinsic call is), never in MV context (a single value is taken).
   Without this, a self-tail-call in an intrinsic argument inherits the tail
   context, fires TCO (a br/leave to the TCO loop), and the intrinsic call that
   follows becomes unreachable dead code; its side effect silently lost
   (e.g. (defun f (n) (if (zerop n) 0 (print (f (1- n))))) never printing). Mirrors
   compile-unary-call / compile-args-array, which already bind both. NOT for
   tail/MV-transparent intrinsics (the/when/unless/min/max/values/...): those use a
   bare (compile-expr ...) as their whole result and must keep the caller's context."
  (let ((*in-tail-position* nil) (*in-mv-context* nil))
    (compile-expr arg)))

;; The type functions the TYPEP rewrite needs, looked up by name the first time a compilation wants them
;; (the SBCL cross-compile host has no DOTCL package). The load-time probes *KNOWN-TYPE-NAME-P-FN* and
;; *TYPEXPAND-1-FN* were NIL in the shipped compiler, so the rewrite never ran.
(defvar *typep-rewrite-fns* nil
  "NIL until resolved, then (KNOWN-TYPE-NAME-P . TYPEXPAND-1) functions, or :NONE where DOTCL has none.")

(defun %typep-rewrite-fns ()
  "(values KNOWN-TYPE-NAME-P-FN TYPEXPAND-1-FN), or NIL when the runtime has no such functions."
  (when (null *typep-rewrite-fns*)
    (setq *typep-rewrite-fns*
          (or (ignore-errors
               (let ((k (find-symbol "KNOWN-TYPE-NAME-P" "DOTCL"))
                     (x (find-symbol "TYPEXPAND-1" "DOTCL")))
                 (and k x (fboundp k) (fboundp x)
                      (cons (symbol-function k) (symbol-function x)))))
              :none)))
  (if (consp *typep-rewrite-fns*)
      (values (car *typep-rewrite-fns*) (cdr *typep-rewrite-fns*))
      nil))

(defun %typep-integer-bounds (spec)
  "The inclusive bounds (LO HI) of the integer type SPEC, each an integer or *, for a well-formed
   (INTEGER [lo [hi]]), (UNSIGNED-BYTE [n]), (SIGNED-BYTE n) or (MOD n), else NIL."
  (setf spec (%integer-spec-inclusive spec))
  (when (and (consp spec) (listp (cdr spec)) (null (cdr (last (cdr spec)))))
    (let ((args (cdr spec)))
      (flet ((int-or-star (a) (or (integerp a) (eq a '*))))
        (case (car spec)
          (integer (and (<= (length args) 2) (every #'int-or-star args)
                        (list (if args (car args) '*) (if (cdr args) (cadr args) '*))))
          (unsigned-byte (and (<= (length args) 1) (every #'int-or-star args)
                              (list 0 (if (integerp (car args)) (1- (expt 2 (car args))) '*))))
          (signed-byte (and (= (length args) 1) (integerp (car args)) (plusp (car args))
                            (list (- (expt 2 (1- (car args)))) (1- (expt 2 (1- (car args)))))))
          (mod (and (= (length args) 1) (integerp (car args)) (plusp (car args))
                    (list 0 (1- (car args)))))
          (t nil))))))

(defun %typep-integer-partial (v spec)
  "A test of V against the integer type SPEC that reaches outside int64 (INTEGER 0 *, (INTEGER * 10),
   (UNSIGNED-BYTE 64)): the range test of the part inside int64 and a test of the bignum arms, or NIL
   when SPEC is not such a type. A fixnum object is tested by the first arm only."
  (unless (%typep-int64-range spec)
    (let ((b (%typep-integer-bounds spec)))
      (when (and b (not (and (integerp (first b)) (integerp (second b)) (> (first b) (second b)))))
        (destructuring-bind (lo hi) b
          (let* ((min -9223372036854775808) (max 9223372036854775807)
                 (l (if (integerp lo) (max lo min) min))
                 (h (if (integerp hi) (min hi max) max))
                 (arms (append
                        (when (<= l h) (list `(typep ,v '(integer ,l ,h))))
                        (when (or (eq lo '*) (< lo min))
                          (list `(and (typep ,v 'bignum) (minusp ,v)
                                    ,@(when (integerp lo) `((>= ,v ,lo)))
                                    ,@(when (and (integerp hi) (< hi min)) `((<= ,v ,hi))))))
                        (when (or (eq hi '*) (> hi max))
                          (list `(and (typep ,v 'bignum) (plusp ,v)
                                    ,@(when (integerp hi) `((<= ,v ,hi)))
                                    ,@(when (and (integerp lo) (> lo max)) `((>= ,v ,lo)))))))))
            (and arms (if (cdr arms) (cons 'or arms) (car arms)))))))))

(defun %typep-spec-expansion (v spec depth)
  "A form testing V against the constant type SPEC by its parts, or NIL when
   SPEC is best left to TYPEP whole. DEFTYPEs known now are expanded (CLHS
   3.2.2.3 lets compiled code assume they keep their definition) when the
   expansion can itself be taken apart or is a type name."
  (labels ((part (s)
             (or (%typep-spec-expansion v s (1+ depth)) `(typep ,v ',s))))
    (cond
      ((> depth 16) nil)
      ((and (symbolp spec) spec (not (eq spec t))
            (not (eq (symbol-package spec) (find-package "COMMON-LISP")))
            (let ((k (%typep-rewrite-fns))) (and k (eq (funcall k spec) :deftype)))
            (null (find-class spec nil)))
       (multiple-value-bind (e expanded)
           (handler-case (funcall (nth-value 1 (%typep-rewrite-fns)) spec) (error () (values nil nil)))
         (and expanded (not (eq e spec))
              (or (%typep-spec-expansion v e (1+ depth))
                  ;; Not taken apart further (an INTEGER range, say): the test of the expansion itself, which
                  ;; compiles as the same type written out does, not the TYPEP of the DEFTYPE name.
                  `(typep ,v ',e)))))
      ;; KEYWORD is a plain test; (VECTOR * N) is a vector whose total size is N (the fill
      ;; pointer does not count: CLHS 4.2.3 reads the dimension of the array, not LENGTH).
      ((eq spec 'keyword) `(keywordp ,v))
      ;; BASE-CHAR is a character below code 128, STANDARD-CHAR the newline and codes 32 to 126:
      ;; two compares of the code instead of the general type interpreter.
      ((eq spec 'base-char) `(and (characterp ,v) (< (char-code ,v) 128)))
      ((eq spec 'standard-char)
       `(and (characterp ,v) (or (eql (char-code ,v) 10) (<= 32 (char-code ,v) 126))))
      ;; The bare name UNSIGNED-BYTE is (INTEGER 0 *).
      ((eq spec 'unsigned-byte) (%typep-integer-partial v '(unsigned-byte)))
      ((and (consp spec) (member (car spec) '(integer unsigned-byte signed-byte mod))
            (%typep-integer-partial v spec)))
      ((and (consp spec) (eq (car spec) 'vector) (consp (cdr spec)) (eq (cadr spec) '*)
            (consp (cddr spec)) (typep (caddr spec) '(integer 0 #.most-positive-fixnum))
            (null (cdddr spec)))
       `(and (vectorp ,v) (= (array-dimension ,v 0) ,(caddr spec))))
      ((not (and (consp spec) (listp (cdr spec)))) nil)
      ((and (member (car spec) '(or and)) (cdr spec))
       (cons (car spec) (mapcar #'part (cdr spec))))
      ((and (eq (car spec) 'not) (consp (cdr spec)) (null (cddr spec)))
       `(not ,(part (cadr spec))))
      ((and (eq (car spec) 'eql) (consp (cdr spec)) (null (cddr spec)))
       `(,(if (symbolp (cadr spec)) 'eq 'eql) ,v ',(cadr spec)))
      ((and (eq (car spec) 'member) (cdr spec) (<= (length (cdr spec)) 8))
       `(or ,@(mapcar (lambda (o) `(,(if (symbolp o) 'eq 'eql) ,v ',o)) (cdr spec))))
      (t nil))))

(defun %typep-constant-rewrite (expr)
  "(TYPEP x 'SPEC) rewritten by %TYPEP-SPEC-EXPANSION, or NIL."
  (when (and (not *cross-compiling*) (%typep-rewrite-fns)
             (consp expr) (eq (car expr) 'typep)
             (consp (cdr expr)) (consp (cddr expr)) (null (cdddr expr))
             (not (local-function-entry 'typep)))
    (let ((type-arg (caddr expr)))
      (when (and (consp type-arg) (eq (car type-arg) 'quote)
                 (consp (cdr type-arg)) (null (cddr type-arg)))
        (let* ((v (gensym "TYPEP"))
               (form (%typep-spec-expansion v (cadr type-arg) 0)))
          (when form
            `(let ((,v ,(cadr expr))) ,form)))))))

(defun %builtin-type-spec-p (spec)
  "True when SPEC names only COMMON-LISP types and numbers: nothing a later DEFTYPE,
   DEFCLASS or DEFSTRUCT can change the answer for."
  (cond ((null spec) t)
        ((symbolp spec) (and (eq (symbol-package spec) (find-package "COMMON-LISP")) t))
        ((numberp spec) t)
        ((consp spec) (and (%builtin-type-spec-p (car spec))
                           (let ((rest (cdr spec)))
                             (loop while (consp rest)
                                   always (%builtin-type-spec-p (pop rest)))
                             t)))
        (t nil)))

(defun %subtypep-constant-rewrite (expr)
  "(SUBTYPEP 'A 'B) with two constant specifiers, as the (VALUES ...) it means."
  (when (and (not *cross-compiling*)
             (consp expr) (eq (car expr) 'subtypep)
             (consp (cdr expr)) (consp (cddr expr)) (null (cdddr expr))
             (not (local-function-entry 'subtypep)))
    (let ((a (cadr expr)) (b (caddr expr)))
      (when (and (consp a) (eq (car a) 'quote) (consp (cdr a)) (null (cddr a))
                 (consp b) (eq (car b) 'quote) (consp (cdr b)) (null (cddr b)))
        (let ((res (handler-case
                       (multiple-value-list (subtypep (cadr a) (cadr b)))
                     (error () nil))))
          (when (and res (= (length res) 2)
                     (or (eq (first res) t) (null (first res)))
                     ;; Only a certain answer about built-in types is folded.
                     (eq (second res) t)
                     (%builtin-type-spec-p (cadr a))
                     (%builtin-type-spec-p (cadr b)))
            (list 'values (list 'quote (first res)) (list 'quote (second res)))))))))

(defun %logbit-rewrite (expr)
  "(LOGBITP k x) with K a literal in 0..61 and X a fixnum, or (LOGTEST m x) / (LOGTEST x m) with M
   a positive fixnum literal and X a fixnum, as (> (LOGAND ...) 0), and (LOGTEST a b) of two fixnums as (/= (LOGAND a b) 0): native int64 arithmetic and a
   fused compare, not two boxed arguments and a call. The mask is positive, so the LOGAND is
   never negative. NIL when EXPR is not one of those."
  (when (and (not *cross-compiling*) (consp expr) (consp (cdr expr)) (consp (cddr expr))
             (null (cdddr expr))
             (not (local-function-entry (car expr)))
             (not (macrolet-shadowed-p (car expr)))
             (not (member (car expr) *notinline-functions* :test #'equal)))
    (case (car expr)
      (logbitp (let ((k (second expr)) (x (third expr)))
                 (and (typep k '(integer 0 61)) (fixnum-exact-p x)
                      `(> (logand ,x ,(ash 1 k)) 0))))
      (logtest (let ((a (second expr)) (b (third expr)))
                 (cond ((and (typep a '(integer 1 #.most-positive-fixnum)) (fixnum-exact-p b))
                        `(> (logand ,a ,b) 0))
                       ((and (typep b '(integer 1 #.most-positive-fixnum)) (fixnum-exact-p a))
                        `(> (logand ,a ,b) 0))
                       ;; two fixnum expressions: the AND is a fixnum, so no boxed argument and no call
                       ((and (fixnum-exact-p a) (fixnum-exact-p b))
                        `(/= (logand ,a ,b) 0))
                       (t nil))))
      (t nil))))

(defun %ash-sum-split (args)
  "(ASH (+ A B) -K) of two variables or literals that are exact fixnums, with K a literal from 1 to 62 and the
   sum not provably an int64 itself (the midpoint (ash (+ lo hi) -1) of a binary search over bare FIXNUM
   variables), as the sum of the shifted operands and the carry of their low bits: floor((a+b)/2^k) =
   (a>>k) + (b>>k) + ((a mod 2^k + b mod 2^k)>>k). Every term is in int64, so the whole stays on the raw
   int64 path where the sum would take the promoting add (a bignum on overflow). Else NIL."
  (let ((sum (first args)) (k (second args)))
    (when (and (integerp k) (<= -62 k -1)
               (consp sum) (eq (car sum) '+) (= (length sum) 3)
               (not (local-function-entry '+)) (not (local-function-entry 'ash))
               (not (local-function-entry 'logand))
               (not (member 'ash *notinline-functions*)) (not (member '+ *notinline-functions*))
               (let ((a (cadr sum)) (b (caddr sum)))
                 (and (or (integerp a) (and (symbolp a) a (not (keywordp a)) (not (eq a t))))
                      (or (integerp b) (and (symbolp b) b (not (keywordp b)) (not (eq b t))))
                      (fixnum-exact-p a) (fixnum-exact-p b)
                      (not (fixnum-exact-p sum)))))
      (let* ((a (cadr sum)) (b (caddr sum)) (m (1- (ash 1 (- k)))))
        `(+ (+ (ash ,a ,k) (ash ,b ,k))
            (ash (+ (logand ,a ,m) (logand ,b ,m)) ,k))))))

(defun %strip-the-fixnum-literal (form)
  "(THE FIXNUM n) / (THE INTEGER n) / (THE (SIGNED-BYTE 64) n) for an integer literal n of that type is n."
  (if (and (consp form) (eq (car form) 'the) (consp (cdr form)) (consp (cddr form)) (null (cdddr form))
           (integerp (caddr form))
           (member (cadr form) '(fixnum integer (signed-byte 64) (signed-byte 63) (signed-byte 62)) :test #'equal)
           (typep (caddr form) (cadr form))
           (not (local-function-entry 'the)))
      (caddr form)
      form))

(defun %member-test-name (form)
  "EQL, EQUAL, CHAR=, or CHAR-EQUAL when FORM is #'name for one of them (a global function: not shadowed
   by a local one), else NIL."
  (and (consp form) (eq (car form) 'function) (consp (cdr form)) (null (cddr form))
       (member (cadr form) '(eql equal char= char-equal))
       (not (local-function-entry (cadr form)))
       (not (member (cadr form) *notinline-functions* :test #'equal))
       (cadr form)))

(defun %member-literal-rewrite (expr)
  "(MEMBER x '(c1 ... cn)) in a test position, n <= 8, each ci a character, a
   fixnum or a symbol, rewritten as a chain of EQL tests (only the truth of the
   answer matters there, not the tail), or NIL."
  (when (and (not *cross-compiling*)
             (consp expr) (eq (car expr) 'member)
             (consp (cdr expr)) (consp (cddr expr)) (null (cdddr expr))
             (not (local-function-entry 'member))
             (not (macrolet-shadowed-p 'member))
             (not (member 'member *notinline-functions* :test #'equal)))
    (let ((lst (caddr expr)))
      (when (and (consp lst) (eq (car lst) 'quote) (consp (cdr lst)) (null (cddr lst))
                 (listp (cadr lst)) (null (cdr (last (cadr lst))))
                 (<= 1 (length (cadr lst)) 8)
                 (every (lambda (c) (or (characterp c) (symbolp c)
                                        (typep c '(signed-byte 62))))
                        (cadr lst)))
        (let ((v (gensym "MEM")))
          `(let ((,v ,(cadr expr)))
             (or ,@(mapcar (lambda (c) `(eql ,v ',c)) (cadr lst)))))))))

(defun compile-struct-typep-value (obj type)
  "COMPILE-STRUCT-TYPEP as a Lisp value: T or NIL, not the branch flag."
  (let ((yes (gen-label "STVYES")) (end-label (gen-label "STVEND")))
    `(,@(compile-struct-typep obj type)
      (:brtrue ,yes)
      ,@(emit-nil)
      (:br ,end-label)
      (:label ,yes)
      ,@(emit-t)
      (:label ,end-label))))

(defun %simple-array-1-element-key (spec)
  "For SPEC = (SIMPLE-ARRAY et (*)) with et a COMMON-LISP name or (UNSIGNED-BYTE n) /
   (SIGNED-BYTE n) that arrays are specialized on: the element type name a vector of it reports
   (what Runtime.SimpleArray1Typep compares), else NIL."
  (if (and (eq spec 'simple-vector) (not *cross-compiling*))
      "T"
  (and (not *cross-compiling*)
       (consp spec) (eq (car spec) 'simple-array) (consp (cdr spec)) (consp (cddr spec))
       (null (cdddr spec))
       (equal (caddr spec) '(*))
       (let ((et (cadr spec)))
         (cond ((member et '(double-float cl:double-float)) "DOUBLE-FLOAT")
               ((member et '(single-float cl:single-float)) "SINGLE-FLOAT")
               ((eq et 'fixnum) "FIXNUM")
               ((eq et 'character) "CHARACTER")
               ((eq et 'bit) "BIT")
               ((eq et t) "T")
               ((and (consp et) (member (car et) '(unsigned-byte signed-byte))
                     (consp (cdr et)) (null (cddr et)) (integerp (cadr et))
                     (member (cadr et) '(8 16 32)))
                (format nil "~A-~D" (if (eq (car et) 'unsigned-byte) "UNSIGNED-BYTE" "SIGNED-BYTE")
                        (cadr et)))
               (t nil))))))

(defun compile-typep-form (expr)
  "The TYPEP form handler: constant quoted type names with a dedicated runtime
   predicate lower to a unary call; everything else goes through Runtime.Typep."
  (let* ((a (cdr expr)) (nargs (length a)))
    (cond
      ((< nargs 2)
       (compile-static-program-error
        (format nil "TYPEP: too few arguments: ~D (expected 2-3)" nargs)))
      ((> nargs 3)
       (compile-static-program-error
        (format nil "TYPEP: too many arguments: ~D (expected 2-3)" nargs)))
      ((progn
         (when (and (consp (cadr a)) (eq (car (cadr a)) 'quote) (consp (cdr (cadr a))))
           (warn-invalid-constant-type-spec (cadr (cadr a))))
         nil))
      ((%typep-constant-rewrite expr)
       (compile-expr (%typep-constant-rewrite expr)))
      ;; (TYPEP x '(INTEGER lo hi)) and its relatives with bounds inside int64: the fused range
      ;; test the branch path uses, as T / NIL.
      ((and (= nargs 2) (not *cross-compiling*)
            (consp (cadr a)) (eq (car (cadr a)) 'quote) (consp (cdr (cadr a)))
            (consp (cadr (cadr a)))
            (%typep-int64-range (cadr (cadr a))))
       (compile-expr `(if ,expr t nil)))
      (t
       (let ((type-arg (cadr a)))
         (cond
           ((and (= nargs 2)
                 (consp type-arg) (eq (car type-arg) 'quote)
                 (%struct-type-test-type-p (cadr type-arg)))
            (compile-struct-typep-value (car a) (cadr type-arg)))
           ;; (SIMPLE-ARRAY et (*)) for an element type with storage of its own: one call that
           ;; compares the vector's element type name, no specifier interpreted at run time.
           ((and (= nargs 2) (consp type-arg) (eq (car type-arg) 'quote)
                 (%simple-array-1-element-key (cadr type-arg)))
            `(,@(compile-value-arg (car a))
              (:ldstr ,(%simple-array-1-element-key (cadr type-arg)))
              (:call "Runtime.SimpleArray1Typep")))
           ((and (consp type-arg) (eq (car type-arg) 'quote) (symbolp (cadr type-arg)))
             (let* ((type-name (cadr type-arg))
                    (predicate (cdr (assoc type-name
                                     '((cons . "Runtime.Consp")
                                       (list . "Runtime.Listp")
                                       (null . "Runtime.Not")
                                       (number . "Runtime.Numberp")
                                       (integer . "Runtime.Integerp")
                                       (rational . "Runtime.Rationalp")
                                       (fixnum . "Runtime.Fixnump")
                                       (bignum . "Runtime.Bignump")
                                       (ratio . "Runtime.Ratiop")
                                       (single-float . "Runtime.SingleFloatp")
                                       (short-float . "Runtime.SingleFloatp")
                                       (double-float . "Runtime.DoubleFloatp")
                                       (long-float . "Runtime.DoubleFloatp")
                                       (float . "Runtime.Floatp")
                                       (complex . "Runtime.Complexp")
                                       (symbol . "Runtime.Symbolp")
                                       (string . "Runtime.Stringp")
                                       (simple-string . "Runtime.SimpleStringp")
                                       (character . "Runtime.Characterp")
                                       (function . "Runtime.Functionp")
                                       (atom . "Runtime.Atom")
                                       (vector . "Runtime.Vectorp")
                                       (sequence . "Runtime.Sequencep")
                                       (array . "Runtime.Arrayp")
                                       (bit-vector . "Runtime.BitVectorp")
                                       (hash-table . "Runtime.Hash_table_p")
                                       (package . "Runtime.Packagep"))))))
               (if predicate
                   (compile-unary-call (list (car a)) predicate "TYPEP")
                   (compile-binary-call (list (car a) type-arg) "Runtime.Typep"))))
           (t (compile-binary-call (list (car a) type-arg) "Runtime.Typep"))))))))

(defun %mvc-values-list-pair (x var)
  "For X = (MULTIPLE-VALUE-CALL F (VALUES-LIST A) (VALUES-LIST B)) where exactly one of A, B is
   the symbol VAR: (:REST-LAST F-FORM LIST-FORM) when VAR is B, (:REST-FIRST F-FORM LIST-FORM)
   when VAR is A (the other being LIST-FORM); else NIL."
  (and (consp x) (eq (car x) 'multiple-value-call) (consp (cdr x)) (consp (cddr x))
       (consp (cdddr x)) (null (cddddr x))
       (let ((a (caddr x)) (b (cadddr x)))
         (and (consp a) (eq (car a) 'values-list) (consp (cdr a)) (null (cddr a))
              (consp b) (eq (car b) 'values-list) (consp (cdr b)) (null (cddr b))
              (cond ((and (eq (cadr b) var) (not (eq (cadr a) var)))
                     (list :rest-last (cadr x) (cadr a)))
                    ((and (eq (cadr a) var) (not (eq (cadr b) var)))
                     (list :rest-first (cadr x) (cadr b))))))))

(defun %rest-var-only-applied-p (body var)
  "True when every occurrence of VAR in BODY (leaving out quoted data and declarations) is the
   last argument of an APPLY. Only then may (APPLY f ... VAR) take its arguments straight from
   the frame's argument array (*REST-FORWARD*): a rest list that is read, passed to another
   function or changed in place (mito edits its INITARGS with (PUSH x (GETF initargs k)) in a
   helper) must be the list that APPLY then sees, and it is consed when it is used that way."
  (labels ((walk (x)
             (cond ((eq x var) nil)
                   ((atom x) t)
                   ((member (car x) '(quote declare)) t)
                   ;; A place that is an APPLY form: (setf (apply #'f a VAR) v) is not a call of f with
                   ;; the arguments spread, whatever the other occurrences of VAR are.
                   ((and (member (car x) '(setf psetf incf decf push pushnew pop rotatef shiftf remf))
                         (some (lambda (y) (and (consp y) (eq (car y) 'apply))) (cdr x)))
                    nil)
                   ((let ((m (%mvc-values-list-pair x var)))
                      (and m (walk (second m)) (walk (third m)))))
                   ((and (eq (car x) 'apply) (consp (cdr x)) (listp (cdr x)) (cddr x)
                         (null (cdr (last x))))
                    (let ((args (cdr x)))
                      (and (every #'walk (butlast args))
                           (or (eq (car (last args)) var) (walk (car (last args)))))))
                   (t (loop for y = x then (cdr y)
                            while (consp y)
                            always (walk (car y))
                            finally (return (or (null y) (walk y))))))))
    (every #'walk body)))

(defun %rest-forward-mvc (expr rf)
  "(MULTIPLE-VALUE-CALL F (VALUES-LIST L) (VALUES-LIST REST)) (or with REST first), REST being the
   &REST variable of the frame (see *REST-FORWARD*): the call takes the rest from the frame's
   argument array, and the other list's elements."
  (destructuring-bind (sym key args-idx start) *rest-forward*
    (declare (ignore sym key))
    (let* ((rest-first (eq (first rf) :rest-first))
           (mode (%call-site-mv-mode (list (second rf) (third rf))))
           (tf (gen-local "RMF")) (tl (gen-local "RML")))
      `((:declare-local ,tf "LispObject")
        (:declare-local ,tl "LispObject")
        ,@(let ((*in-tail-position* nil) (*in-mv-context* nil)) (compile-expr (second rf)))
        (:stloc ,tf)
        ,@(let ((*in-tail-position* nil) (*in-mv-context* nil)) (compile-expr (third rf)))
        (:stloc ,tl)
        (:ldloc ,tf) (:ldloc ,tl) (:ldarg ,args-idx) (:ldc-i4 ,start)
        (:ldc-i4 ,(if rest-first 1 0))
        ,@mode
        (:call ,(if mode "Runtime.ApplyListRestM" "Runtime.ApplyListRest"))))))

(defun %rest-forward-apply (expr)
  "(APPLY F A... REST) with REST the &REST variable of the frame being compiled (see
   *REST-FORWARD*), as a call taking the arguments from the frame's argument array.
   One to three leading arguments are passed to the runtime entry as they are (ApplyArgs1 /
   ApplyArgs2 / ApplyArgs3), without an array for them."
  (destructuring-bind (sym key args-idx start) *rest-forward*
    (declare (ignore sym key))
    (let* ((f (second expr))
           (fixed (butlast (cddr expr)))
           (nfixed (length fixed))
           (direct (<= 1 nfixed 3))
           (mode (and (<= 2 (length (cdr expr)) 4) (%call-site-mv-mode (cdr expr))))
           (tf (gen-local "RFF")) (ta (gen-local "RFA"))
           (txs (loop repeat nfixed collect (gen-local "RFX"))))
      `((:declare-local ,tf "LispObject")
        (:declare-local ,ta "LispObject[]")
        ,@(loop for tx in txs collect `(:declare-local ,tx "LispObject"))
        ,@(let ((*in-tail-position* nil) (*in-mv-context* nil)) (compile-expr f))
        (:stloc ,tf)
        ;; Each leading argument is evaluated into a local before F is put on the stack: its code
        ;; may leave a BLOCK / loop with a LEAVE, which empties the evaluation stack.
        ,@(when direct
            (let ((*in-tail-position* nil) (*in-mv-context* nil))
              (loop for a in fixed for tx in txs
                    append `(,@(compile-value-arg a) (:stloc ,tx)))))
        ,@(cond (direct nil)
                (fixed (compile-args-array fixed))
                (t '((:ldnull))))
        ,@(unless direct `((:stloc ,ta)))
        (:ldloc ,tf)
        ,@(if direct
              (loop for tx in txs collect `(:ldloc ,tx))
              `((:ldloc ,ta)))
        (:ldarg ,args-idx) (:ldc-i4 ,start)
        ,@mode
        (:call ,(if direct
                    (format nil "Runtime.ApplyArgs~D~A" nfixed (if mode "M" ""))
                    (if mode "Runtime.ApplyArgsM" "Runtime.ApplyArgs")))))))

(defun %aref-raw-index-p (idx)
  "True when IDX is fixnum-typed or an arithmetic call that may be lowered by COMPILE-INDEX-TO-LONG."
  (or (fixnum-long-lowerable-p idx)
      (and (consp idx)
           (member (car idx) '(+ - * 1+ 1- mod rem)))))

(defun compile-aref-form (expr)
  "The AREF form handler. Numeric/float-backed array locals read the element
   raw (long / r8) and box once here for the value context; arithmetic
   subscripts are lowered by COMPILE-INDEX-TO-LONG so fixnums stay unboxed."
  (let ((s (%aref-of-the-string expr)))
    (when s (return-from compile-aref-form (compile-expr s))))
  (let* ((args (cdr expr))
         (idxs (cdr args))
         (num-info (numeric-array-aref-info expr))
         (float-kind (numeric-array-aref-float-kind expr))
         (native (and (<= 2 (length args) 4)
                      (every #'%aref-raw-index-p idxs))))
    (cond
      (num-info
       `(,@(compile-numeric-aref-as-long (first args) idxs (car num-info))
         (:call "Fixnum.Make")))
      ((numeric-array-aref-u64-p expr)
       `(,@(compile-u64-aref-bits (first args) idxs)
         (:call "Runtime.BoxU64")))
      (float-kind
       `(,@(compile-numeric-aref-float
            (first args) idxs (car (numeric-array-aref-entry expr)))
         ,@(ecase float-kind
             (:double '((:newobj "DoubleFloat")))
             (:single '((:conv-r4) (:newobj "SingleFloat"))))))
      (t
       (case (length args)
         (2 (if native
                (compile-aref-native-index-call (first args) idxs "Runtime.ArefL")
                (compile-binary-call args "Runtime.Aref")))
         (3 (if native
                (compile-aref-native-index-call (first args) idxs "Runtime.Aref2DL")
                (compile-ternary-call args "Runtime.Aref2D")))
         (4 (if native
                (compile-aref-native-index-call (first args) idxs "Runtime.Aref3DL")
                (compile-quaternary-call args "Runtime.Aref3D")))
         (t `(,@(compile-args-array args) (:call "Runtime.ArefMulti"))))))))

(defun %sinkable-store-operand-p (o names)
  "True when O, an array or index operand of a store, can be evaluated after the forms of a wrapper that binds NAMES
   with the same result: a literal, a plain lexical variable the wrapper does not bind, or a sum or difference of
   such with a literal (babel's (+ index offset))."
  (or (integerp o)
      (and (symbolp o) o (not (constantp o))
           (simple-expr-p o)
           (not (special-var-p o))
           (not (member o names :test #'eq)))
      (and (consp o) (member (car o) '(+ -)) (= (length o) 3)
           (symbolp (car o)) (not (local-function-entry (car o)))
           (%sinkable-store-operand-p (cadr o) names)
           (%sinkable-store-operand-p (caddr o) names))))

(defun %store-operand-variables (operands)
  "The variables the sinkable store OPERANDS read."
  (let ((vars '()))
    (labels ((walk (o) (cond ((and (symbolp o) o (not (integerp o))) (push o vars))
                             ((consp o) (mapc #'walk (cdr o))))))
      (mapc #'walk operands))
    vars))

(defun %aref-set-let-sunk (expr)
  "(%AREF-SET A I... (LET BINDINGS DECL... FORM... LAST)) as
   (LET BINDINGS DECL... FORM... (%AREF-SET A I... LAST)), when that evaluates
   the same: A and each I are literals or plain lexical variables that the LET
   neither binds nor assigns, and it declares nothing special. The store then
   sees LAST, whose type the LET's bindings make known. Else NIL.
   The same for a value wrapped in PROGN, LOCALLY, MACROLET or SYMBOL-MACROLET
   (a library's generated code wraps its stored value in a MACROLET of an error
   handler): the operands are variables, which no macro definition can change, and
   a SYMBOL-MACROLET must not name one of them."
  (let* ((args (cdr expr))
         (val (car (last args)))
         (operands (butlast args)))
    (when (and (consp val) (symbolp (car val))
               (not (local-function-entry (car val)))
               (or (and (member (car val) '(let let* macrolet symbol-macrolet))
                        (consp (cdr val)) (listp (cadr val))
                        (consp (cddr val)))
                   (and (member (car val) '(progn locally)) (consp (cdr val)))))
      (let* ((wrapper (car val))
             (plain (member wrapper '(progn locally)))
             (bindings (if plain nil (cadr val)))
             (names (if (member wrapper '(let let* symbol-macrolet))
                        (mapcar (lambda (b) (if (consp b) (car b) b)) bindings)
                        nil))
             (body (if plain (cdr val) (cddr val)))
             (decls (if (eq wrapper 'progn)
                        nil
                        (loop while (and (consp (car body)) (eq (caar body) 'declare))
                              collect (pop body)))))
        (when (and body
                   (every (lambda (o) (%sinkable-store-operand-p o names)) operands)
                   (notany (lambda (d)
                             (some (lambda (s) (and (consp s) (eq (car s) 'special)))
                                   (cdr d)))
                           decls)
                   (let ((vars (remove-duplicates (%store-operand-variables operands))))
                     (or (null vars)
                         (null (find-mutated-and-captured-vars
                                (list val) (mapcar #'var-name vars))))))
          (if plain
              `(,wrapper ,@decls ,@(butlast body)
                         (,(car expr) ,@operands ,(car (last body))))
              `(,wrapper ,bindings ,@decls ,@(butlast body)
                         (,(car expr) ,@operands ,(car (last body))))))))))

(defun %masked-store-parts (val aref-form)
  "(X . MASK) when VAL is (LOGAND X MASK) or (LDB (BYTE SIZE 0) X) with a literal MASK, AREF-FORM is an element of
   an integer-backed array whose range holds [0, MASK], and VAL is not already lowered natively; else NIL."
  (let* ((info (and (consp val) (numeric-array-aref-info aref-form)))
         (parts (and info
                     (cond ((and (eq (car val) 'logand) (= (length val) 3) (not (local-function-entry 'logand)))
                            (cond ((and (integerp (caddr val)) (not (integerp (cadr val)))) (cons (cadr val) (caddr val)))
                                  ((and (integerp (cadr val)) (not (integerp (caddr val)))) (cons (caddr val) (cadr val)))))
                           ((and (eq (car val) 'ldb) (= (length val) 3) (not (local-function-entry 'ldb))
                                 (not (local-function-entry 'byte)))
                            (let ((spec (%literal-byte-spec (cadr val))))
                              (and spec (eql (cdr spec) 0) (cons (caddr val) (1- (ash 1 (car spec)))))))))))
    (and parts
         (integerp (cdr parts)) (<= 0 (cdr parts)) (< (cdr parts) (ash 1 62))
         (<= (cadr info) 0) (<= (cdr parts) (cddr info))
         (not (fixnum-long-lowerable-p val))
         parts)))

(defvar *push-mask-macros-may-return* nil
  "True while %PUSH-MASK-INTO is inside a MACROLET whose definitions mention RETURN-FROM or RETURN: a macro of it can
   return from a block that is inside the wrapper without its name appearing there.")

(defun %push-mask-into (x mask)
  "X with (LOGAND ... MASK) applied to each value X can produce, when X is built of IF, PROGN, LET, LET*,
   LOCALLY, MACROLET, SYMBOL-MACROLET and a BLOCK nothing returns from by name; else NIL. The value of the
   result is (LOGAND X MASK) for every evaluation of X, and each of its tails is a mask of one form."
  (flet ((tail (form) (or (%push-mask-into form mask) (list 'logand form mask))))
    (and (consp x) (symbolp (car x))
         (not (local-function-entry (car x)))
         (case (car x)
           (if (and (consp (cdr x)) (consp (cddr x)) (consp (cdddr x)) (null (cddddr x))
                    (list 'if (cadr x) (tail (caddr x)) (tail (cadddr x)))))
           (progn (and (consp (cdr x)) (null (cdr (last x)))
                       `(progn ,@(butlast (cdr x)) ,(tail (car (last x))))))
           (locally (let* ((body (cdr x))
                           (decls (loop while (and (consp (car body)) (eq (caar body) 'declare))
                                        collect (pop body))))
                      (and body (null (cdr (last x)))
                           `(locally ,@decls ,@(butlast body) ,(tail (car (last body)))))))
           ((let let* macrolet symbol-macrolet)
            (and (consp (cdr x)) (listp (cadr x)) (consp (cddr x)) (null (cdr (last x)))
                 (let* ((*push-mask-macros-may-return*
                          (or *push-mask-macros-may-return*
                              (and (eq (car x) 'macrolet)
                                   (or (not (eql (%count-symbol 'return-from (cadr x) 20000) 0))
                                       (not (eql (%count-symbol 'return (cadr x) 20000) 0))))))
                        (body (cddr x))
                        (decls (loop while (and (consp (car body)) (eq (caar body) 'declare))
                                     collect (pop body))))
                   (and body
                        `(,(car x) ,(cadr x) ,@decls ,@(butlast body) ,(tail (car (last body))))))))
           (block (and (consp (cdr x)) (symbolp (cadr x)) (cadr x) (consp (cddr x)) (null (cdr (last x)))
                       (not *push-mask-macros-may-return*)
                       (eql (%count-symbol (cadr x) (cddr x) 20000) 0)
                       (notany (lambda (f) (form-macroexpands-to-return-from-p (cadr x) f 0)) (cddr x))
                       `(block ,(cadr x) ,@(butlast (cddr x)) ,(tail (car (last x))))))
           (t nil)))))

(defun %control-chain-has-block-p (x)
  "True when some tail of X, a form built of IF, PROGN, LET, LET*, LOCALLY, MACROLET and SYMBOL-MACROLET, is a BLOCK:
   the shape the masked-store path takes as an object and the raw path takes once the mask is on each tail."
  (and (consp x) (symbolp (car x))
       (case (car x)
         (block t)
         (if (and (consp (cdr x)) (consp (cddr x)) (consp (cdddr x))
                  (or (%control-chain-has-block-p (caddr x)) (%control-chain-has-block-p (cadddr x)))))
         (progn (and (consp (cdr x)) (%control-chain-has-block-p (car (last x)))))
         ((locally let let* macrolet symbol-macrolet)
          (and (consp (cdr x)) (consp (last x)) (%control-chain-has-block-p (car (last x)))))
         (t nil))))

(defun %aref-set-mask-pushed (expr)
  "(%AREF-SET A I... (LOGAND X MASK)) or (... (LDB (BYTE N 0) X)) into an integer array whose elements hold
   [0, MASK], with X an IF / LET / PROGN / MACROLET / BLOCK form (babel's encoders store the value of such a form
   through UB-SET, which masks it), as (%AREF-SET A I... X') with the mask applied on each tail of X, so that the
   store sees a value whose range is the mask's. Else NIL."
  (let* ((args (cdr expr))
         (val (car (last args)))
         (aref-form `(aref ,(first args) ,@(butlast (cdr args))))
         (parts (and (consp val) (%masked-store-parts val aref-form)))
         (pushed (and parts (%control-chain-has-block-p (car parts))
                      (%push-mask-into (car parts) (cdr parts)))))
    (and pushed `(,(car expr) ,@(butlast args) ,pushed))))

(defun compile-%aref-set-form (expr)
  "The %AREF-SET form handler (the setf expansion of AREF). Mirrors
   COMPILE-AREF-FORM: numeric/float-backed locals store raw with matching
   value types; a mismatched value falls to the general coercing path."
  (let ((a (and (= (length (cdr expr)) 3) (%aref-of-the-string `(aref ,(second expr) ,(third expr))))))
    (when a
      (return-from compile-%aref-set-form
        (compile-expr `(%char-set ,(second a) ,(third a) ,(fourth expr))))))
  (let ((pushed (%aref-set-mask-pushed expr)))
    (when pushed (return-from compile-%aref-set-form (compile-%aref-set-form pushed))))
  (let ((sunk (%aref-set-let-sunk expr)))
    (when sunk
      ;; What the LET was proven to store still holds for its last form.
      (let* ((last (car (last (car (last sunk)))))
             (r (and (consp last) (%store-value-range (car (last expr)))))
             (*sunk-store-ranges* (if r
                                      (acons last r *sunk-store-ranges*)
                                      *sunk-store-ranges*)))
        (return-from compile-%aref-set-form (compile-expr sunk)))))
  (let* ((args (cdr expr))
         (idxs (butlast (cdr args)))
         ;; A constant folded here, not only inside the typed predicates, so
         ;; the store below also treats it as the literal operand it is.
         (val (let ((v (fold-constant-symbol (car (last args)))))
                ;; A BLOCK stored into an integer array: its value is wanted as a raw int64,
                ;; where a RETURN-FROM to it can store raw (see %COMPILE-BLOCK-LONG-RETURNS).
                (if (and (consp v) (eq (car v) 'block) (consp (cdr v)) (symbolp (cadr v)) (cadr v)
                         (cddr v)
                         (not (local-function-entry 'block))
                         (numeric-array-aref-info `(aref ,(first args) ,@idxs)))
                    (list '%checked-long v)
                    v)))
         (aref-form `(aref ,(first args) ,@idxs))
         ;; (SETF (AREF V I) (LOGAND X MASK)) with a literal MASK that the elements can all hold, X anything
         ;; but a form the raw paths already take: the masked value is computed from X as an object.
         (val (let ((m (%masked-store-parts val aref-form)))
                (if m (list '%masked-long (car m) (cdr m)) val)))
         ;; An integer element cannot hold a bignum, so a value whose top-level
         ;; +, -, * is computed with an overflow check is as good as an exact
         ;; one (COMPILE-NUMERIC-AREF-SET lowers it with COMPILE-EXPR-TO-LONG).
         (num-info (and (fixnum-long-lowerable-p val)
                        (numeric-array-aref-info aref-form)))
         (float-kind (numeric-array-aref-float-kind aref-form))
         (native (and (<= 3 (length args) 5)
                      (every #'%aref-raw-index-p idxs))))
    (cond
      (num-info
       (compile-numeric-aref-set (first args) idxs val (car num-info)))
      ((numeric-array-aref-u64-p aref-form)
       (compile-u64-aref-set (first args) idxs val))
      ((and float-kind
            (ecase float-kind
              (:double (double-float-typed-p val))
              (:single (single-float-typed-p val))))
       (compile-numeric-aref-set-float
        (first args) idxs val
        (car (numeric-array-aref-entry aref-form)) float-kind))
      (t
       (case (length args)
         (3 (cond ((and native (consp (first args)) (eq (car (first args)) '%check-sbit)
                        (= (length (first args)) 2))
                   ;; (SETF (SBIT A I) V): SbitSetL makes the simple-bit-array check
                   ;; itself, in the same call as the store.
                   (cond
                     ((and (integerp val) (<= 0 val 1) (= (length idxs) 1)
                           (bit-backing-entry (second (first args))))
                      (compile-bit-backing-set (bit-backing-entry (second (first args)))
                                               (second (first args)) (first idxs) val))
                     (t
                   (if (and (integerp val) (<= 0 val 1) (simple-expr-p (second (first args)))
                            (every (function simple-expr-p) idxs))
                       ;; The value is the literal 0 or 1: it goes in raw, not as a Fixnum object that
                       ;; SbitSetL would unwrap (a sieve clears a bit per step).
                       `(,@(let ((*in-tail-position* nil) (*in-mv-context* nil))
                             (compile-expr (second (first args))))
                         ,@(loop for idx in idxs append (compile-index-to-long idx))
                         (:ldc-i8 ,val)
                         (:call "Runtime.SbitSetLL")
                         (:call "Fixnum.Make"))
                       (compile-aref-native-index-call (second (first args)) idxs "Runtime.SbitSetL" val)))))
                  (native
                   (compile-aref-native-index-call (first args) idxs "Runtime.ArefSetL" val))
                  (t (compile-ternary-call args "Runtime.ArefSet"))))
         (4 (if native
                (compile-aref-native-index-call (first args) idxs "Runtime.ArefSet2DL" val)
                (compile-quaternary-call args "Runtime.ArefSet2D")))
         (5 (if native
                (compile-aref-native-index-call (first args) idxs "Runtime.ArefSet3DL" val)
                (compile-quinary-call args "Runtime.ArefSet3D")))
         (t `(,@(compile-args-array args) (:call "Runtime.ArefSetMulti"))))))))

(defun compile-declaim-form (expr)
  "The DECLAIM form handler. Each spec has a compile-time half (this file /
   the rest of the compilation must already see it) and a load-time half
   (a PROCLAIM form compiled into the output); ftype feeds the return-type
   table that fixnum-typed-p consults."
  (let ((proclaim-forms nil))
    (dolist (spec (cdr expr))
      (cond
        ((and (consp spec) (eq (car spec) 'special))
         (dolist (sym (cdr spec))
           (note-global-special sym))
         (push `(proclaim ',spec) proclaim-forms))
        ;; (declaration name...). Skipped while cross-compiling so the SBCL
        ;; host's own proclamations stay untouched.
        ((and (consp spec) (eq (car spec) 'declaration))
         (unless *cross-compiling* (proclaim spec))
         (push `(proclaim ',spec) proclaim-forms))
        ;; (notinline name...) / (inline name...): same two halves.
        ((and (consp spec) (member (car spec) '(notinline inline)))
         (unless *cross-compiling* (proclaim spec))
         (push `(proclaim ',spec) proclaim-forms))
        ;; (optimize ...): the qualities decide what we emit for the functions
        ;; compiled after this point -- a debugger frame per call, an interrupt
        ;; poll per loop back-edge. A body declaring the quality itself still
        ;; overrides this (CLHS 3.3.4).
        ((and (consp spec) (eq (car spec) 'optimize))
         (%note-global-proclamation spec)
         (push `(proclaim ',spec) proclaim-forms))
        ((%type-declaration-spec-p spec)
         (%note-global-proclamation spec)
         (unless *cross-compiling*
           (push `(proclaim ',spec) proclaim-forms)))
        ;; (ftype (function (arg-types...) return-type) name...)
        ((and (progn (%note-declaimed-ftype-names spec) nil)))
        ((and (consp spec) (eq (car spec) 'ftype)
              (consp (cadr spec))
              (eq (car (cadr spec)) 'function)
              (cddr (cadr spec)))
         (let ((ret (car (last (cadr spec)))))
           (dolist (name (cddr spec))
             (when (symbolp name)
               (setf (gethash name *function-return-types*) ret)
               (setf (gethash name *function-arg-types*) (cadr (cadr spec)))
               (remhash name *inferred-return-type-names*))))
         ;; The load-time half, so an image that loads the fasl compiles
         ;; calls against the declared type too (%PROCLAIM-COMPILER-INFO).
         (unless *cross-compiling*
           (push `(proclaim ',spec) proclaim-forms)))))
    (if proclaim-forms
        (compile-progn (append (nreverse proclaim-forms) (list nil)))
        (emit-nil))))

;; The type check of a structure slot store when the value is already known to
;; be of the slot's type. A typed slot's store was preceded by
;; Runtime.CheckSlotType on the boxed value even when the value was an int64
;; local of a fixnum slot or a double of a double-float slot, so the store
;; boxed the value (24 B) only to check it, and the store itself then took the
;; raw value anyway.
(defun %slot-check-inline-type-p (val ty)
  "True when the slot check of VAL against TY can first test TYPEP inline: TY
   is a standard structure or a type whose TYPEP compiles to a direct test, and
   VAL is a variable, which the test and the call may both read."
  (and (not *cross-compiling*)
       (symbolp val) val (not (eq val t)) (not (keywordp val))
       (symbolp ty) ty
       (or (member ty '(integer fixnum symbol cons list character function string))
           (let ((info (gethash ty *struct-info*)))
             (and info (null (getf info :type-option)))))))

;; A slot type that is a compound of simple tests (OR / AND / NOT of type names with a
;; direct predicate, structure names, integer ranges inside a fixnum object, and
;; DEFTYPEs that expand to those, and other type names, which go to the runtime
;; TYPEP) is tested inline before CheckSlotType is called:
;; the call only decides a value the inline test did not accept, so it signals
;; as it always did.
(defun %slot-inline-form (v spec depth)
  "A form testing the variable V against the type SPEC made only of tests that
   compile to a few instructions, or NIL when some part of SPEC is not one."
  (let ((preds '((null . null) (cons . consp) (list . listp) (symbol . symbolp)
                 (string . stringp) (character . characterp) (function . functionp)
                 (integer . integerp) (number . numberp) (atom . atom))))
    (cond
      ((> depth 8) nil)
      ((eq spec t) t)
      ((eq spec 'fixnum) `(%fixnum-range-p ,v -9223372036854775808 9223372036854775807))
      ((and (symbolp spec) spec (assoc spec preds))
       `(,(cdr (assoc spec preds)) ,v))
      ((%typep-int64-range spec)
       (let ((r (%typep-int64-range spec))) `(%fixnum-range-p ,v ,(car r) ,(cdr r))))
      ((and (symbolp spec) spec
            (let ((info (gethash spec *struct-info*)))
              (and info (null (getf info :type-option)))))
       `(typep ,v ',spec))
      ((and (consp spec) (listp (cdr spec)) (member (car spec) '(or and)) (cdr spec))
       (let ((parts (mapcar (lambda (p) (%slot-inline-form v p (1+ depth))) (cdr spec))))
         (and (every #'identity parts)
              (cons (car spec)
                    ;; Direct tests first in an OR: the table lookup of a class
                    ;; name is only paid by a value none of them took.
                    (if (eq (car spec) 'or)
                        (append (remove-if #'%slot-generic-leaf-p parts)
                                (remove-if-not #'%slot-generic-leaf-p parts))
                        parts)))))
      ((and (consp spec) (eq (car spec) 'not) (consp (cdr spec)) (null (cddr spec)))
       (let ((p (%slot-inline-form v (cadr spec) (1+ depth))))
         (and p `(not ,p))))
      ;; A DEFTYPE known now is taken apart, as TYPEP of a constant type is
      ;; (%TYPEP-SPEC-EXPANSION): compiled code may assume it keeps its definition
      ;; (CLHS 3.2.2.3).
      ((and (symbolp spec) spec
            (not (eq (symbol-package spec) (find-package "COMMON-LISP")))
            *known-type-name-p-fn* *typexpand-1-fn*
            (eq (funcall *known-type-name-p-fn* spec) :deftype)
            (null (find-class spec nil)))
       (multiple-value-bind (e expanded)
           (handler-case (funcall *typexpand-1-fn* spec) (error () (values nil nil)))
         (and expanded (not (eq e spec)) (%slot-inline-form v e (1+ depth)))))
      ((and (consp spec) (eq (car spec) 'member) (cdr spec) (listp (cdr spec))
            (<= (length (cdr spec)) 8))
       `(or ,@(mapcar (lambda (o) `(,(if (symbolp o) 'eq 'eql) ,v ',o)) (cdr spec))))
      ;; Any other type name: TYPEP of the name (Runtime.IsTrueTypep).
      ((and (symbolp spec) spec *known-type-name-p-fn*
            (funcall *known-type-name-p-fn* spec))
       `(typep ,v ',spec))
      (t nil))))

(defun %slot-generic-leaf-p (form)
  "Is FORM an inline slot test that goes to the runtime TYPEP of a class name?"
  (and (consp form) (eq (car form) 'typep)
       (let ((ty (cadr (caddr form))))
         (not (and (symbolp ty) (gethash ty *struct-info*))))))

(defun %slot-inline-test-form (val ty)
  "The inline test of the variable VAL against the slot type TY, or NIL."
  (and (not *cross-compiling*)
       (symbolp val) val (not (eq val t)) (not (keywordp val))
       (if (and (symbolp ty) ty (%slot-check-inline-type-p val ty))
           `(typep ,val ',ty)
           (and (not (eq ty t)) (%slot-inline-form val ty 0)))))

(defun %slot-store-value-of-type-p (val ty)
  "True when the value of VAL, a variable or a constant, is statically of TY,
   the declared type of a structure slot, so the check of the store has nothing
   to find. Integer types by range (EXPR-INT-RANGE), DOUBLE-FLOAT and
   SINGLE-FLOAT by the float paths' own predicates."
  (cond ((eq ty t) t)
        ((eq ty 'fixnum) (and (fixnum-typed-p val) t))
        ((integer-type-range ty)
         (let ((want (integer-type-range ty))
               (have (expr-int-range val)))
           (and have (<= (car want) (car have)) (<= (cdr have) (cdr want)))))
        ((member ty '(double-float long-float)) (and (double-float-typed-p val) t))
        ((eq ty 'single-float) (and (single-float-typed-p val) t))
        ((and (symbolp ty) ty)
         (let ((have (%static-value-type val)))
           (and have (%proven-subtype-p have ty))))
        ;; A compound type (OR NULL FIXNUM), (MEMBER ...) and the like, and a constant stored: the answer is known now.
        ((consp ty)
         (multiple-value-bind (v foundp) (%slot-constant-value val)
           (and foundp (not (%type-mentions-p ty (quote satisfies))) (ignore-errors (typep v ty)) t)))
        (t nil)))

(defun %type-mentions-p (ty sym)
  "True when the symbol SYM occurs anywhere in the type specifier TY."
  (cond ((eq ty sym) t)
        ((consp ty) (or (%type-mentions-p (car ty) sym) (%type-mentions-p (cdr ty) sym)))
        (t nil)))

(defun %slot-constant-value (expr)
  "(values V T) when EXPR is a literal (a number, character, string, keyword, T, NIL or a quoted datum), else (values NIL NIL)."
  (cond ((and (consp expr) (eq (car expr) 'quote) (consp (cdr expr))) (values (cadr expr) t))
        ((or (numberp expr) (characterp expr) (stringp expr) (keywordp expr) (eq expr t)) (values expr t))
        ((null expr) (values nil t))
        (t (values nil nil))))

(defun %static-value-type (expr)
  "A type symbol EXPR's value is known to be of, because a check already made
   sure of it, or NIL: a constant, a variable in CSTATE-PROVEN-TYPE-LOCALS, or a
   read of a structure slot with a declared type (the store of the slot was
   checked)."
  (cond ((or (and (consp expr) (eq (car expr) 'quote) (consp (cdr expr)))
             (integerp expr) (characterp expr) (stringp expr) (keywordp expr)
             (eq expr t) (null expr))
         (let ((v (if (consp expr) (cadr expr) expr)))
           (typecase v
             (null 'null)
             (symbol 'symbol)
             (fixnum 'fixnum)
             (integer 'integer)
             (character 'character)
             (string 'string)
             (cons 'cons)
             (t nil))))
        ;; (%REQUIRE-REAL X): checked to be a real number.
        ((and (consp expr) (symbolp (car expr)) (string= (symbol-name (car expr)) "%REQUIRE-REAL"))
         'real)
        ((and (symbolp expr) (boundp '*cstate*))
         (let ((key (lookup-local expr)))
           (let ((ty (and key (cdr (assoc key (cstate-proven-type-locals) :test #'equal)))))
             (and (symbolp ty) ty))))
        ((and (consp expr) (symbolp (car expr)) (consp (cdr expr)) (null (cddr expr))
              (not *cross-compiling*)
              (not (local-function-entry (car expr))))
         (let ((ty (gethash (car expr) *struct-accessor-types*)))
           (and ty (symbolp ty) (not (eq ty t)) ty)))
        (t nil)))

(defun %proven-subtype-p (have want)
  "True when every value of type HAVE is of type WANT, both symbols: the same
   name, a structure that includes WANT, or standard CL types SUBTYPEP orders."
  (or (eq have want)
      (and (gethash have *struct-info*)
           (loop for s = (getf (gethash have *struct-info*) :parent)
                   then (getf (gethash s *struct-info*) :parent)
                 while s
                 thereis (eq s want)))
      (and (eq (symbol-package have) (find-package "COMMON-LISP"))
           (eq (symbol-package want) (find-package "COMMON-LISP"))
           (member have '(null fixnum integer bit character base-char standard-char
                          symbol cons list string simple-string function
                          double-float single-float))
           (member want '(null fixnum integer bit character base-char standard-char
                          symbol cons list string simple-string function
                          double-float single-float real number atom))
           (values (subtypep have want)))))

(defun %tco-args-checked-p (args)
  "True when a self tail call with ARGS may loop past the entry's parameter
   checks: the label after them was emitted, and each checked parameter gets an
   argument known to be of its checked type."
  (let ((e (cstate-tco-checked)))
    (and e (eq (car e) (cstate-tco-loop-label)) (second e)
         (every (lambda (c)
                  (let ((pos (position (car c) (cstate-tco-param-entries)
                                       :key #'car :test #'equal))
                        (spec (cdr c)))
                    (and pos (< pos (length args)) (symbolp spec) spec
                         (let ((ty (%static-value-type (nth pos args))))
                           (and ty (%proven-subtype-p ty spec))))))
                (cddr e)))))

(defun %proven-arg-type (var spec)
  "SPEC, when the entry check of parameter VAR declared SPEC leaves VAR known
   to be of it (a type symbol); else NIL."
  (and spec (not (eq spec t))
       (or (and (symbolp spec)
                (or (gethash spec *struct-info*)
                    (member spec '(fixnum integer character symbol cons list string function
                                   double-float single-float))))
           (%the-checked-array-type-p spec))
       (symbolp var) var
       spec))

;; A structure with raw slots built from values already raw. %MAKE-STRUCT boxed
;; every value into the slot array and the structure's constructor unboxed the
;; raw ones again, keeping the box in the array too.
(defun %make-struct-raw-plan (expr)
  "For (%MAKE-STRUCT 'NAME V...) of a structure NAME with raw slot storage
   (*STRUCT-RAW-LAYOUTS*) where every value going to a raw slot is statically
   of that slot's raw kind: (VERSION . KINDS), KINDS one (KIND . RAW-POSITION)
   per value, KIND :BOXED :LONG :DOUBLE or :SINGLE. Else NIL."
  (let ((q (cadr expr)) (vals (cddr expr)))
    (when (and (consp q) (eq (car q) 'quote) (symbolp (cadr q)) (cadr q)
               (not *cross-compiling*))
      (let ((entry (gethash (cadr q) *struct-raw-layouts*)))
        (when (and entry (<= 1 (length vals) 31) (= (length vals) (length (cdr entry))))
          (let ((kinds (loop for (pos . kind) in (cdr entry)
                             for v in vals
                             collect (cons (cond ((< pos 0) :boxed)
                                                 ((and (eql kind 1) (double-float-typed-p v)) :double)
                                                 ((and (eql kind 2) (single-float-typed-p v)) :single)
                                                 ((and (eql kind 0) (fixnum-typed-p v)) :long)
                                                 (t (return-from %make-struct-raw-plan nil)))
                                           pos))))
            (when (find :boxed kinds :key #'car :test-not #'eq)
              (cons (car entry) kinds))))))))

;;; Return a raw store's result: the original object for a variable or constant.
(defun %struct-raw-store-result (val default)
  "The result of a raw slot store of VAL, or DEFAULT when VAL must be boxed."
  (if (if (symbolp val)
          (not (nth-value 1 (lookup-symbol-macro val)))
          (constantp val))
      `((:pop) ,@(compile-value-arg val))
      default))

(defun %compile-make-struct-raw (expr plan)
  "Instructions for EXPR as %MAKE-STRUCT-RAW-PLAN planned it: each value into a
   temporary of its kind, in order, then the boxed ones into a LispObject[]
   (none when every slot is raw), and the raw bits as the arguments of
   Runtime.MakeStructRawInline (at most four) or in an Int64[] for
   Runtime.MakeStructRaw."
  (let* ((version (car plan)) (kinds (mapcar #'car (cdr plan)))
         (positions (mapcar #'cdr (cdr plan))) (n (length kinds))
         (name-tmp (gen-local "MKSNAME"))
         (temps (loop for k in kinds
                      collect (gen-local (if (eq k :boxed) "MKSV" "MKSR"))))
         (nraw (count :boxed kinds :test-not #'eq))
         (all-raw (= nraw n))
         (mask (loop for k in kinds for i from 0
                     sum (ash (ecase k (:boxed 0) (:long 1) (:double 2) (:single 3)) (* 2 i))))
         (*in-tail-position* nil) (*in-mv-context* nil))
    `((:declare-local ,name-tmp "LispObject")
      ,@(compile-value-arg (cadr expr)) (:stloc ,name-tmp)
      ,@(loop for v in (cddr expr) for k in kinds for tmp in temps
              append `((:declare-local ,tmp ,(if (eq k :boxed) "LispObject" "Int64"))
                       ,@(ecase k
                           (:boxed (compile-value-arg v))
                           (:long (compile-expr-to-long v))
                           (:double `(,@(compile-as-double v) (:call "Runtime.DoubleBits")))
                           (:single `(,@(compile-as-single v) (:call "Runtime.SingleBits"))))
                       (:stloc ,tmp)))
      (:ldloc ,name-tmp)
      ,@(cond
          ;; At most four slots, some boxed and some raw: the boxed values go as
          ;; arguments (by slot), and the instance keeps them in its own fields.
          ((and (not all-raw) (<= n 4) (<= nraw 4))
           (loop for i from 0 below 4
                 append (let ((tmp (and (< i n) (eq (nth i kinds) :boxed) (nth i temps))))
                          (if tmp `((:ldloc ,tmp)) '((:ldnull))))))
          (all-raw '((:ldnull)))
          (t `((:ldc-i4 ,n) (:newarr "LispObject")
               ,@(loop for k in kinds for tmp in temps for i from 0
                       when (eq k :boxed)
                         append `((:dup) (:ldc-i4 ,i) (:ldloc ,tmp) (:stelem-ref))))))
      ,@(if (<= nraw 4)
            `(,@(loop for p from 0 below 4
                      collect (let ((tmp (loop for k in kinds for tmp in temps for pos in positions
                                               when (and (not (eq k :boxed)) (eql pos p))
                                                 return tmp)))
                                (if tmp `(:ldloc ,tmp) '(:ldc-i8 0))))
              (:ldc-i4 ,version) (:ldc-i8 ,mask) (:ldc-i4 ,n) (:ldc-i4 ,nraw)
              (:call ,(if (and (not all-raw) (<= n 4))
                          "Runtime.MakeStructRawInlineBoxed"
                          "Runtime.MakeStructRawInline")))
            `((:ldc-i4 ,nraw) (:newarr "Int64")
              ,@(loop for k in kinds for tmp in temps for pos in positions
                      unless (eq k :boxed)
                        append `((:dup) (:ldc-i4 ,pos) (:ldloc ,tmp) (:stelem-i8)))
              (:ldc-i4 ,version) (:ldc-i8 ,mask) (:ldc-i4 ,n)
              (:call "Runtime.MakeStructRaw"))))))

;;; The IL of a C# method, as DOTNET-CS:DISASSEMBLE-CS returns it, rewritten
;;; into instructions of this compiler for splicing into the function being
;;; compiled (the %INLINE-CS-SPLICED form below).
;;;
;;; Roslyn writes the compact encodings: an argument, local or small constant
;;; in the opcode itself (ldarg.1, stloc.0, ldc.i4.3, ldc.i4.m1), one-byte
;;; operands (ldarg.s, ldc.i4.s) and one-byte branch offsets (br.s, blt.s,
;;; bne.un.s ...). Each is turned into the general instruction here. The method's
;;; arguments become ARG-LOCALS, its own locals (listed by the leading (:LOCALS
;;; ...)) become fresh locals of the enclosing function, its IL_xxxx labels
;;; become fresh labels, and a RET leaves the value on the stack: the last one
;;; falls through, an earlier one branches to the end. Returns the list.
(defun %inline-cs-translate (instrs arg-locals)
  (let ((label-map (make-hash-table :test #'equal))
        (cs-locals #())
        (end-label nil)
        (out '()))
    (labels ((label (k)
               (let ((name (if (symbolp k) (symbol-name k) (princ-to-string k))))
                 (or (gethash name label-map)
                     (setf (gethash name label-map) (gen-label "INLINECS")))))
             (arg (n)
               (or (and (< -1 n (length arg-locals)) (nth n arg-locals))
                   (error "inline-cs: the C# body reads argument ~D of ~D" n (length arg-locals))))
             (loc (n)
               (if (< -1 n (length cs-locals))
                   (aref cs-locals n)
                   (error "inline-cs: the C# body uses local ~D, not declared" n)))
             (suffix (op start)
               ;; The N of LDARG-N / LDLOC-N / STLOC-N / LDC-I4-N.
               (parse-integer (symbol-name op) :start start))
             (emit (ins) (push ins out))
             (local-type (cs-type)
               ;; A slot's type as the IL stack sees it. Unsigned and signed
               ;; slots of one width load and store alike; a narrower slot
               ;; (byte, short, char) truncates on store and has no equal here.
               (cond ((member cs-type '("System.Int64" "System.UInt64") :test #'string=) "Int64")
                     ((member cs-type '("System.Int32" "System.UInt32" "System.Boolean")
                              :test #'string=)
                      "Int32")
                     ((string= cs-type "System.Double") "Double")
                     ((string= cs-type "System.Single") "Single")
                     (t (error "inline-cs: a C# local of type ~A is not supported" cs-type)))))
      (loop for (ins . rest) on instrs
            for op = (car ins)
            do (case op
                 (:locals
                  (setq cs-locals
                        (coerce (loop for ty in (cadr ins)
                                      collect (let ((l (gen-local "INLINECS_LOC")))
                                                (emit `(:declare-local ,l ,(local-type ty)))
                                                l))
                                'vector)))
                 (:ldc-i4-m1 (emit '(:ldc-i4 -1)))
                 ((:ldc-i4-0 :ldc-i4-1 :ldc-i4-2 :ldc-i4-3 :ldc-i4-4
                   :ldc-i4-5 :ldc-i4-6 :ldc-i4-7 :ldc-i4-8)
                  (emit `(:ldc-i4 ,(suffix op 7))))
                 (:ldc-i4-s (emit `(:ldc-i4 ,(cadr ins))))
                 ((:ldarg-0 :ldarg-1 :ldarg-2 :ldarg-3)
                  (emit `(:ldloc ,(arg (suffix op 6)))))
                 ((:ldarg-s :ldarg) (emit `(:ldloc ,(arg (cadr ins)))))
                 ((:starg-s :starg) (emit `(:stloc ,(arg (cadr ins)))))
                 ((:ldloc-0 :ldloc-1 :ldloc-2 :ldloc-3)
                  (emit `(:ldloc ,(loc (suffix op 6)))))
                 ((:ldloc-s :ldloc) (emit `(:ldloc ,(loc (cadr ins)))))
                 ((:stloc-0 :stloc-1 :stloc-2 :stloc-3)
                  (emit `(:stloc ,(loc (suffix op 6)))))
                 ((:stloc-s :stloc) (emit `(:stloc ,(loc (cadr ins)))))
                 ((:br-s :br) (emit `(:br ,(label (cadr ins)))))
                 ((:brfalse-s :brfalse) (emit `(:brfalse ,(label (cadr ins)))))
                 ((:brtrue-s :brtrue) (emit `(:brtrue ,(label (cadr ins)))))
                 ((:beq-s :beq) (emit `(:beq ,(label (cadr ins)))))
                 ((:bge-s :bge) (emit `(:bge ,(label (cadr ins)))))
                 ((:bgt-s :bgt) (emit `(:bgt ,(label (cadr ins)))))
                 ((:ble-s :ble) (emit `(:ble ,(label (cadr ins)))))
                 ((:blt-s :blt) (emit `(:blt ,(label (cadr ins)))))
                 ((:bne-un-s :bne-un) (emit `(:bne ,(label (cadr ins)))))
                 ((:bge-un-s :bge-un) (emit `(:bge-un ,(label (cadr ins)))))
                 ((:bgt-un-s :bgt-un) (emit `(:bgt-un ,(label (cadr ins)))))
                 ((:ble-un-s :ble-un) (emit `(:ble-un ,(label (cadr ins)))))
                 ((:blt-un-s :blt-un) (emit `(:blt-un ,(label (cadr ins)))))
                 (:switch (emit `(:switch ,(mapcar #'label (cadr ins)))))
                 (:label (emit `(:label ,(label (cadr ins)))))
                 (:nop nil)
                 (:ret
                  ;; The value stays on the stack. The last RET falls through.
                  (when rest
                    (unless end-label (setq end-label (gen-label "INLINECS_END")))
                    (emit `(:br ,end-label))))
                 ((:ldarga :ldarga-s :ldloca :ldloca-s)
                  (error "inline-cs: the C# body takes an address (~A), which is not supported"
                         op))
                 (t (emit ins))))
      (when end-label (emit `(:label ,end-label)))
      (nreverse out))))

;;; Mapping functions called with a literal LAMBDA.
;;;
;;; (MAPCAR (LAMBDA (X) ...) L) used to build a closure per call (a LispFunction,
;;; its body delegate and the captured-variable array) only to hand it to the
;;; runtime walker. When the function argument is a lambda expression written in
;;; place, the call is opened into a loop instead, and the lambda becomes an FLET
;;; function that is only ever called directly, which the compiler lowers without
;;; making a closure object. The lambda's body sits in the FLET definition,
;;; lexically outside every binding, block and tag of the loop, so it sees exactly
;;; the environment the lambda saw. The list forms are evaluated in order, after
;;; the (side-effect free) function form, as before.

(defun %map-literal-lambda (form)
  "The lambda expression FORM is, as (LAMBDA ...) or #'(LAMBDA ...), else NIL."
  (let ((lam (cond ((and (consp form) (eq (car form) 'lambda)
                         (not (macrolet-shadowed-p 'lambda)))
                    form)
                   ((and (consp form) (eq (car form) 'function)
                         (consp (cdr form)) (null (cddr form))
                         (consp (cadr form)) (eq (car (cadr form)) 'lambda))
                    (cadr form)))))
    (and lam (consp (cdr lam)) (listp (cadr lam)) lam)))

(defun %map-lambda-accepts-p (lambda-list nargs)
  "True when LAMBDA-LIST is an ordinary lambda list of required, &OPTIONAL, &REST
   and &AUX parameters only, and accepts NARGS arguments."
  (let ((required 0) (optional 0) (rest nil) (state :required))
    (do ((p lambda-list (cdr p)))
        ((atom p) (and (null p)
                       (<= required nargs)
                       (or rest (<= nargs (+ required optional)))))
      (let ((x (car p)))
        (cond ((eq x '&optional)
               (unless (eq state :required) (return nil))
               (setq state :optional))
              ((eq x '&rest)
               (unless (member state '(:required :optional)) (return nil))
               (setq state :rest))
              ((eq x '&aux) (setq state :aux))
              ((member x lambda-list-keywords) (return nil))
              ((eq state :required)
               (unless (and (symbolp x) x (not (keywordp x))) (return nil))
               (incf required))
              ((eq state :optional) (incf optional))
              ((eq state :rest) (setq rest t) (setq state :after-rest))
              ((eq state :after-rest) (return nil)))))))

(defun %mapcan-singleton-lambda-p (lam)
  "True when LAM returns a fresh one-element list: its body is one (LIST form) and LIST is
   the global function, not a local FLET / LABELS / MACROLET binding of that name."
  (let ((body (cddr lam)))
    (and (consp body)
         (not (local-function-entry (quote list)))
         (not (member (quote list) *macrolet-shadowed*))
         (null (cdr body))
         (let ((form (car body)))
           (and (consp form)
                (eq (car form) 'list)
                (consp (cdr form))
                (null (cddr form)))))))

(defun %map-lambda-expansion (op args)
  "The form (MAPCAR / MAPC / MAPCAN / SOME / EVERY / NOTANY / NOTEVERY OP) with
   arguments ARGS opens into, when the function argument is a literal lambda that
   accepts one argument per list and OP is not declared NOTINLINE. Else NIL.
   The lambda becomes an FLET function and the loop a %MAP-OPEN form in its body
   (COMPILE-%MAP-OPEN), whose call template names the cursor variables."
  (let ((lam (and (consp args) (consp (cdr args))
                  (%map-literal-lambda (car args))))
        (lists (cdr args)))
    (when (and lam
               (%map-lambda-accepts-p (cadr lam) (length lists))
               (not (member op *notinline-functions*))
               (not (%global-notinline-p op))
               ;; SOME and friends also walk vectors; only one sequence is opened.
               (or (member op '(mapcar mapc mapcan)) (null (cdr lists))))
      (let* ((fn (gensym "MAPFN"))
             (curs (mapcar (lambda (l) (declare (ignore l)) (gensym "MAPC")) lists))
             (open-op (if (and (eq op 'mapcan) (%mapcan-singleton-lambda-p lam))
                          'mapcan-singleton
                          op)))
        `(flet ((,fn ,@(cdr lam)))
           ,@(when (%map-body-exits-p (cddr lam))
               `((declare (inline ,fn))))
           (%map-open ',open-op (,fn ,@(mapcar (lambda (c) `(car ,c)) curs)) ,@lists))))))

(defun %map-nil-lambda-expansion (args)
  "The loop (MAP NIL (LAMBDA (X) ...) SEQ) opens into, as %MAP-LAMBDA-EXPANSION
   does for SOME: one sequence, result type NIL. Else NIL."
  (let ((type (car args))
        (lam (and (consp (cdr args)) (consp (cddr args)) (null (cdddr args))
                  (%map-literal-lambda (cadr args)))))
    (when (and lam
               (or (null type) (equal type '(quote nil)))
               (%map-lambda-accepts-p (cadr lam) 1)
               (not (member 'map *notinline-functions*))
               (not (%global-notinline-p 'map)))
      (let ((fn (gensym "MAPFN"))
            (cur (gensym "MAPC")))
        `(flet ((,fn ,@(cdr lam)))
           ,@(when (%map-body-exits-p (cddr lam))
               `((declare (inline ,fn))))
           (%map-open 'map-nil (,fn (car ,cur)) ,(caddr args)))))))

(defun %maphash-lambda-expansion (args)
  "The loop (MAPHASH (LAMBDA (K V) ...) TABLE) opens into when the function is a literal
   lambda of two arguments, else NIL. Inlined, an exit by RETURN-FROM, RETURN or GO is a jump
   (from the function MAPHASH calls it is a .NET exception), and the call of the lambda per entry
   is a jump instead of a call through the function object. The walk is the snapshot MAPHASH takes
   (Runtime.HashWalkBegin), released by the cleanup."
  (let ((lam (and (consp args) (consp (cdr args)) (null (cddr args))
                  (%map-literal-lambda (car args)))))
    (when (and lam
               (%map-lambda-accepts-p (cadr lam) 2)
               (not (member 'maphash *notinline-functions*))
               (not (%global-notinline-p 'maphash)))
      (let ((fn (gensym "MAPFN"))
            (w (gensym "HWALK"))
            (top (gensym "HTOP")))
        `(flet ((,fn ,@(cdr lam)))
           (declare (inline ,fn))
           (let ((,w (%hash-walk-begin ,(cadr args))))
             (unwind-protect
                  (tagbody
                     ,top
                     (when (%hash-walk-next ,w)
                       (,fn (%hash-walk-key ,w) (%hash-walk-value ,w))
                       (go ,top)))
               (%hash-walk-end ,w)))
           nil)))))

(defun %map-body-exits-p (body)
  "True when BODY is written with RETURN-FROM, RETURN or GO. Out of the FLET
   function such an exit is a non-local one; inlined into the loop it is a jump."
  (let ((budget 5000))
    (labels ((walk (x)
               (cond ((<= (decf budget) 0) nil)
                     ((atom x) (member x '(return-from return go)))
                     (t (or (walk (car x)) (walk (cdr x)))))))
      (walk body))))

(defun %mapcan-tail-instrs (xkey target)
  "Instructions storing the tail cons of piece XKEY in TARGET."
  (let ((notcons (gen-label "MCNC"))
        (longp (gen-label "MCLONG"))
        (done (gen-label "MCDONE")))
    `((:ldloc ,xkey)
      (:call "Runtime.IsConsObject")
      (:brfalse ,notcons)
      (:ldloc ,xkey)
      (:call "Runtime.Cdr")
      (:ldsfld "Nil.Instance")
      (:ceq)
      (:brfalse ,longp)
      (:ldloc ,xkey)
      (:br ,done)
      (:label ,longp)
      (:ldloc ,xkey)
      (:call "Runtime.Last")
      (:br ,done)
      (:label ,notcons)
      (:ldsfld "Nil.Instance")
      (:label ,done)
      (:stloc ,target))))

(defun compile-%map-open (expr)
  "Compile (%MAP-OPEN 'OP (FN (CAR C1) ...) LIST1 ...), the loop a mapping call
   with a literal lambda opens into (%MAP-LAMBDA-EXPANSION). C1 ... are the
   cursors over the lists; the call is the only place the lambda's function is
   reached.

   The loop is put together here rather than written as a LET around a DO. Its
   variables are the compiler's own: the lambda's body is in the FLET
   definition, so nothing can capture or even see them. The analyses a LET and a
   TAGBODY run on their bodies (capture and mutation scans, type inference on
   the bindings) would find nothing, and they cost several times what compiling
   the call does. The steps of the loop are still ordinary forms over these
   variables, compiled as such.

   MAPCAR: the results are collected through a tail pointer. With one list the
   list must be proper (checked when the walk is done), as the runtime MAPCAR;
   several stop at the first that runs out. MAPC returns the first list. MAPCAN
   follows NCONC's rules, as the library MAPCAN: a NIL piece adds nothing, a
   non-list piece is allowed only last. SOME / EVERY / NOTANY / NOTEVERY / MAP NIL
   take one sequence: a list is walked with ENDP, anything else with LENGTH and
   AREF.
   Every value is the primary value only."
  (destructuring-bind (qop call &rest lists) (cdr expr)
    (let* ((op (cadr qop))
           (curs (mapcar #'cadr (cdr call)))
           (vars '())
           (decls '())
           (inits '()))
      (flet ((slot (sym type)
               (let ((key (gen-local (var-name sym))))
                 (push (cons sym key) vars)
                 (push `(:declare-local ,key ,type) decls)
                 key)))
        ;; The list forms, in order, in the enclosing scope.
        (loop for c in curs
              for l in lists
              do (let ((key (slot c "LispObject")))
                   (setf inits
                         (append inits
                                 (let ((*in-tail-position* nil) (*in-mv-context* nil))
                                   (compile-expr l))
                                 `((:stloc ,key))))))
        (let* ((r (gensym "MAPR"))
               (rkey (slot r "LispObject"))
               (poll (unless (cstate-no-safepoint)
                       '((:call "ConditionSystem.PollInterrupt"))))
               (top (gen-label "MAPTOP"))
               (end (gen-label "MAPEND"))
               (body
                 (ecase op
                   ((mapcar mapcan mapcan-singleton)
                    (let* ((tl (gensym "MAPT"))
                           (tkey (slot tl "LispObject"))
                           (x (gensym "MAPX"))
                           (xkey (slot x "LispObject"))
                           (nt (gensym "MAPN"))
                           (ntkey (slot nt "LispObject"))
                           (*cstate* (cstate-with *cstate* +cs-locals+
                                                  (append vars (cstate-locals))))
                           (*in-tail-position* nil)
                           (*in-mv-context* nil))
                      (let* ((skiplabel (gen-label "MCSKIP"))
                             (havehead (gen-label "MCHEAD"))
                             (badlabel (gen-label "MCBAD"))
                             (mapcan-body
                              (unless (eq op 'mapcan-singleton)
                               `(,@(%compile-statements `((setq ,x ,call)))
                                (:ldloc ,xkey)
                                (:ldsfld "Nil.Instance")
                                (:ceq)
                                (:brtrue ,skiplabel)
                                (:ldloc ,rkey)
                                (:ldsfld "Nil.Instance")
                                (:ceq)
                                (:brfalse ,havehead)
                                (:ldloc ,xkey)
                                (:stloc ,rkey)
                                ,@(%mapcan-tail-instrs xkey tkey)
                                (:br ,skiplabel)
                                (:label ,havehead)
                                (:ldloc ,tkey)
                                (:ldsfld "Nil.Instance")
                                (:ceq)
                                (:brtrue ,badlabel)
                                ,@(%mapcan-tail-instrs xkey ntkey)
                                (:ldloc ,tkey)
                                (:ldloc ,xkey)
                                (:call "Runtime.Rplacd")
                                (:pop)
                                (:ldloc ,ntkey)
                                (:stloc ,tkey)
                                (:label ,skiplabel))))
                             (mapcan-simple-body
                              (when (eq op 'mapcan-singleton)
                                (%compile-statements
                                 `((setq ,x ,call)
                                   (if ,tl (rplacd ,tl ,x) (setq ,r ,x))
                                   (setq ,tl ,x))))))
                        `(,@(emit-nil) (:stloc ,rkey)
                          ,@(emit-nil) (:stloc ,tkey)
                          (:label ,top)
                          ,@poll
                          ,@(compile-boolean-branch
                             (if (member op '(mapcar mapcan-singleton))
                                 (if (cdr curs)
                                     `(or ,@(mapcar (lambda (c) `(atom ,c)) curs))
                                     `(atom ,(car curs)))
                                 (if (cdr curs)
                                     `(or ,@(mapcar (lambda (c) `(endp ,c)) curs))
                                     `(endp ,(car curs))))
                             end t)
                          ,@(cond
                              ((eq op 'mapcar)
                               (%compile-statements
                                `((setq ,x (cons ,call nil))
                                  (if ,tl (rplacd ,tl ,x) (setq ,r ,x))
                                  (setq ,tl ,x))))
                              ((eq op 'mapcan-singleton) mapcan-simple-body)
                              (t mapcan-body))
                          ,@(%compile-statements
                             `((setq ,@(mapcan (lambda (c) (list c `(cdr ,c))) curs))))
                          (:br ,top)
                          ,@(when (eq op 'mapcan)
                              `((:label ,badlabel)
                                ,@(%compile-statements
                                   `((error 'type-error
                                            :datum ,r :expected-type 'list)))))
                          (:label ,end)
                          ,@(when (and (member op '(mapcar mapcan-singleton))
                                       (null (cdr curs)))
                              (%compile-statements
                               `((when ,(car curs)
                                   (error 'type-error :datum ,(car curs)
                                                      :expected-type 'list)))))))))
                   (mapc
                    (let ((*cstate* (cstate-with *cstate* +cs-locals+
                                                 (append vars (cstate-locals))))
                          (*in-tail-position* nil)
                          (*in-mv-context* nil))
                      `((:ldloc ,(cdr (assoc (car curs) vars))) (:stloc ,rkey)
                        (:label ,top)
                        ,@poll
                        ,@(compile-boolean-branch
                           (if (cdr curs)
                               `(or ,@(mapcar (lambda (c) `(endp ,c)) curs))
                               `(endp ,(car curs)))
                           end t)
                        ,@(%compile-statements
                           `(,call
                             (setq ,@(mapcan (lambda (c) (list c `(cdr ,c))) curs))))
                        (:br ,top)
                        (:label ,end))))
                   ((some every notany notevery map-nil)
                    (let* ((c (car curs))
                           (ckey (cdr (assoc c vars)))
                           (s (gensym "MAPS"))
                           (skey (slot s "LispObject"))
                           (i (gensym "MAPI"))
                           (ikey (slot i "Int64"))
                           (nkey (gen-local "MAPN"))
                           (vtop (gen-label "MAPVTOP"))
                           (vec (gen-label "MAPVEC"))
                           (hit (gen-label "MAPHIT"))
                           (done (gen-label "MAPDONE"))
                           (*cstate* (cstate-with *cstate*
                                       +cs-locals+ (append vars (cstate-locals))
                                       +cs-long-locals+ (cons ikey (cstate-long-locals))))
                           (*in-tail-position* nil)
                           (*in-mv-context* nil))
                      (flet ((step (elt)
                               ;; The call on one element, and the branch out of
                               ;; the loop when it decides the answer.
                               (let ((call (list (car call) elt)))
                                 (case op
                                   (some
                                    `(,@(%compile-statements `((setq ,r ,call)))
                                      ,@(compile-boolean-branch r done t)))
                                   (map-nil (%compile-statements (list call)))
                                   (t (compile-boolean-branch
                                       call hit (eq op 'notany)))))))
                        (push `(:declare-local ,nkey "Int64") decls)
                        `((:ldloc ,ckey) (:stloc ,skey)
                          ,@(compile-boolean-branch `(listp ,s) vec nil)
                          (:label ,top)
                          ,@poll
                          ,@(compile-boolean-branch `(endp ,c) end t)
                          ,@(step `(car ,c))
                          ,@(%compile-statements `((setq ,c (cdr ,c))))
                          (:br ,top)
                          (:label ,vec)
                          ,@(let ((*in-tail-position* nil) (*in-mv-context* nil))
                              (compile-expr `(length ,s)))
                          (:unbox-fixnum)
                          (:stloc ,nkey)
                          (:ldc-i8 0)
                          (:stloc ,ikey)
                          (:label ,vtop)
                          ,@poll
                          (:ldloc ,ikey) (:ldloc ,nkey) (:clt) (:brfalse ,end)
                          ,@(step `(aref ,s ,i))
                          (:ldloc ,ikey) (:ldc-i8 1) (:add) (:stloc ,ikey)
                          (:br ,vtop)
                          ,@(unless (member op '(some map-nil))
                              `((:label ,hit)
                                ,@(if (eq op 'notevery) (emit-t) (emit-nil))
                                (:stloc ,rkey)
                                (:br ,done)))
                          (:label ,end)
                          ,@(if (member op '(every notany)) (emit-t) (emit-nil))
                          (:stloc ,rkey)
                          (:label ,done))))))))
          `(,@(reverse decls)
            ,@inits
            ,@body
            (:call "MultipleValues.Reset")
            (:ldloc ,rkey)))))))

(defun %safety3-typed-bindings (bindings body)
  "BINDINGS of a LET / LET* with each initial value of a variable whose type BODY declares wrapped in
   (%CHECK-DECLARED-TYPE 'type init), so that (SAFETY 3) code signals a TYPE-ERROR for a value of the
   wrong type, as safe code should (CLHS 1.4.2). A literal NIL or 0 init is left alone: LOOP binds its
   variables to those before the first iteration, whatever their declared type. BINDINGS itself when
   the code is not at SAFETY 3 or nothing is declared."
  ;; The safety the body's own (declare (optimize (safety 3))) asks for counts: it is not yet in
  ;; force when this is called, as the function's is.
  (if (not (and (eql (body-safety body) 3) (listp bindings)))
      bindings
      (let ((types '()))
        (dolist (f body)
          (unless (and (consp f) (eq (car f) 'declare)) (return))
          (dolist (spec (cdr f))
            (when (and (consp spec) (symbolp (car spec)) (consp (cdr spec)))
              (cond ((eq (car spec) 'type)
                     (dolist (v (cddr spec)) (when (symbolp v) (push (cons v (cadr spec)) types))))
                    ((member (symbol-name (car spec))
                             '("FIXNUM" "INTEGER" "BIT" "UNSIGNED-BYTE" "SIGNED-BYTE" "STRING" "SYMBOL" "LIST" "CONS" "NUMBER" "FLOAT" "DOUBLE-FLOAT" "SINGLE-FLOAT"
                               "CHARACTER" "SIMPLE-STRING" "VECTOR" "SIMPLE-VECTOR" "REAL" "RATIONAL" "FUNCTION" "HASH-TABLE")
                             :test #'string=)
                     (dolist (v (cdr spec)) (when (symbolp v) (push (cons v (car spec)) types))))))))
        (if (null types)
            bindings
            (mapcar (lambda (b)
                      (if (and (consp b) (consp (cdr b)) (not (member (cadr b) '(nil 0))) (assoc (car b) types)
                               ;; A FIXNUM variable whose init is provably one needs no check of the
                               ;; init, and left unwrapped it is an Int64 slot, where a later SETQ of
                               ;; a non-fixnum is the TYPE-ERROR (the wrapped init made the slot a
                               ;; boxed one that nothing checked after the binding).
                               (not (and (member (cdr (assoc (car b) types)) '(fixnum cl:fixnum))
                                         (fixnum-typed-p (cadr b)))))
                          (list (car b) (list '%check-declared-type (list 'quote (cdr (assoc (car b) types))) (cadr b)))
                          b))
                    bindings)))))

(defun %init-provably-of-type-p (init spec)
  "True when the initial value form INIT is known to satisfy the declared type SPEC without a
   test: a constant of that type, or a form the compiler proves a fixnum / double-float / single-float
   for a declaration of exactly that type."
  (cond ((and (member spec '(fixnum cl:fixnum)) (fixnum-typed-p init)) t)
        ((and (member spec '(double-float cl:double-float)) (double-float-typed-p init)) t)
        ((and (member spec '(single-float cl:single-float)) (single-float-typed-p init)) t)
        ;; A user type (DEFTYPE, SATISFIES) is tested where the value is used, once: asking it here too
        ;; would run a predicate with side effects a second time.
        ((or (null init) (eq init t)) (and (%builtin-type-spec-p spec) (handler-case (typep init spec) (error () nil))))
        ;; A fresh list or hash table: the form says what it is.
        ;; (LIST) with no argument is NIL, which is not a CONS.
        ((and (consp init) (member (car init) '(list cons)) (member spec '(list cl:list))) t)
        ((and (consp init) (member spec '(cons cl:cons))
              (or (eq (car init) 'cons) (and (eq (car init) 'list) (consp (cdr init)))))
         t)
        ((and (consp init) (eq (car init) 'make-hash-table) (member spec '(hash-table cl:hash-table))) t)
        ((or (numberp init) (characterp init) (stringp init) (keywordp init)
             (and (consp init) (eq (car init) 'quote)))
         (let ((v (if (consp init) (cadr init) init)))
           (and (%builtin-type-spec-p spec) (handler-case (typep v spec) (error () nil)))))
        (t nil)))

(defun %declared-bindings-checked-body (bindings body)
  "BODY of a LET / LET* with, after its declarations, the open-coded check of each declared variable
   whose initial value is not provably of its declared type (the check a lambda parameter gets on
   entry), unless the code is at SAFETY 0 or 3 (3 wraps the init instead: %SAFETY3-TYPED-BINDINGS). A
   variable bound to a literal NIL or 0 is left alone: LOOP and the iteration macros bind their
   variables to those before the first iteration, whatever their declared type. BODY itself when
   there is nothing to check."
  (if (or *cross-compiling* (not (listp bindings)) (member (body-safety body) '(0 3)))
      body
      (let* ((cands (loop for b in bindings
                          when (and (consp b) (symbolp (car b)) (consp (cdr b))
                                    (not (member (cadr b) '(nil 0))))
                            collect b))
             (declared (and cands (arg-type-declared-vars body (mapcar #'car cands))))
             (names (loop for (v . spec) in declared
                          for b = (find (var-name v) cands :key (lambda (b) (var-name (car b))) :test #'string=)
                          unless (and b (%init-provably-of-type-p (cadr b) spec))
                            collect v)))
        (if names (insert-simple-decl-checks body names :tco-label nil) body))))

(defun %compile-parse-integer-keywords (args)
  "Instructions for (PARSE-INTEGER STR k v ...) when every k is one of :START :END :RADIX :JUNK-ALLOWED, each once,
   written as a keyword; NIL otherwise (an odd tail, another keyword, a repeated keyword, no keyword)."
  (let ((pairs (cdr args)))
    (when (and pairs (evenp (length pairs)))
      (let ((keys (loop for (k nil) on pairs by #'cddr collect k)))
        (when (and (every (lambda (k) (member k '(:start :end :radix :junk-allowed))) keys)
                   (= (length keys) (length (remove-duplicates keys))))
          (let ((ts (gen-local "PIS"))
                (tmps (loop repeat (length keys) collect (gen-local "PIK"))))
            `((:declare-local ,ts "LispObject")
              ,@(loop for tm in tmps collect `(:declare-local ,tm "LispObject"))
              ,@(let ((*in-tail-position* nil) (*in-mv-context* nil)) (compile-expr (first args))) (:stloc ,ts)
              ,@(loop for (nil v) on pairs by #'cddr for tm in tmps
                      append `(,@(let ((*in-tail-position* nil) (*in-mv-context* nil)) (compile-expr v)) (:stloc ,tm)))
              (:ldloc ,ts)
              ,@(loop for kw in '(:start :end :radix :junk-allowed)
                      for p = (position kw keys)
                      collect (if p `(:ldloc ,(nth p tmps)) '(:ldnull)))
              (:call "Runtime.ParseIntegerAll"))))))))

(defun %compile-parse-integer-single-keyword (args)
  "Instructions for (PARSE-INTEGER STR :RADIX R) or (PARSE-INTEGER STR :JUNK-ALLOWED J)."
  (when (= (length args) 3)
    (let ((str (first args)) (key (second args)) (val (third args)))
      (when (keywordp key)
        (let ((method (case key
                        (:radix "Runtime.ParseIntegerRadix")
                        (:junk-allowed "Runtime.ParseIntegerJunkAllowed")
                        (t nil))))
          (when method
            (let ((ts (gen-local "PIS")) (tv (gen-local "PIV")))
              `((:declare-local ,ts "LispObject")
                (:declare-local ,tv "LispObject")
                ,@(let ((*in-tail-position* nil) (*in-mv-context* nil)) (compile-expr str)) (:stloc ,ts)
                ,@(let ((*in-tail-position* nil) (*in-mv-context* nil)) (compile-expr val)) (:stloc ,tv)
                (:ldloc ,ts)
                (:ldloc ,tv)
                (:call ,method)))))))))

(defun %compile-parse-integer-start-end-junk (args)
  "Instructions for (PARSE-INTEGER STR :START S :END E :JUNK-ALLOWED J), the three keywords in any
   order, each once; NIL otherwise."
  (when (= (length args) 7)
    (let ((keys (list (second args) (fourth args) (sixth args)))
          (vals (list (third args) (fifth args) (seventh args))))
      (when (and (every #'keywordp keys)
                 (equal (sort (copy-list keys) #'string<) '(:end :junk-allowed :start)))
        (let ((ts (gen-local "PIS")) (tmps (loop repeat 3 collect (gen-local "PIK"))))
          `((:declare-local ,ts "LispObject")
            ,@(loop for tm in tmps collect `(:declare-local ,tm "LispObject"))
            ,@(let ((*in-tail-position* nil) (*in-mv-context* nil)) (compile-expr (first args))) (:stloc ,ts)
            ,@(loop for v in vals for tm in tmps
                    append `(,@(let ((*in-tail-position* nil) (*in-mv-context* nil)) (compile-expr v)) (:stloc ,tm)))
            (:ldloc ,ts)
            ,@(loop for k in '(:start :end :junk-allowed)
                    collect `(:ldloc ,(nth (position k keys) tmps)))
            (:call "Runtime.ParseIntegerStartEndJunk")))))))

(defun %compile-parse-integer-start-end (args)
  "Instructions for (PARSE-INTEGER STR :START S :END E), either keyword order; NIL otherwise."
  (when (= (length args) 5)
    (let ((str (first args))
          (k1 (second args)) (v1 (third args))
          (k2 (fourth args)) (v2 (fifth args)))
      (when (and (keywordp k1) (keywordp k2)
                 (or (and (eq k1 :start) (eq k2 :end))
                     (and (eq k1 :end) (eq k2 :start))))
        (let ((ts (gen-local "PIS")) (t1 (gen-local "PI1")) (t2 (gen-local "PI2")))
          `((:declare-local ,ts "LispObject")
            (:declare-local ,t1 "LispObject")
            (:declare-local ,t2 "LispObject")
            ,@(let ((*in-tail-position* nil) (*in-mv-context* nil)) (compile-expr str)) (:stloc ,ts)
            ,@(let ((*in-tail-position* nil) (*in-mv-context* nil)) (compile-expr v1)) (:stloc ,t1)
            ,@(let ((*in-tail-position* nil) (*in-mv-context* nil)) (compile-expr v2)) (:stloc ,t2)
            (:ldloc ,ts)
            (:ldloc ,(if (eq k1 :start) t1 t2))
            (:ldloc ,(if (eq k1 :end) t1 t2))
            (:call "Runtime.ParseIntegerStartEnd")))))))

(let ((h *compile-form-handlers*))

  ;; The shared body of a &key function and its entries (%BUILD-KEY-SHARED-SPECS).
  (setf (gethash '%absent-key h)
        (lambda (expr) (declare (ignore expr)) '((:ldsfld "AbsentKey.Instance"))))
  (setf (gethash '%key-absent-p h)
        (lambda (expr) (compile-expr `(if ,expr t nil))))
  ;; (%RESTORE-BLOCKS (QUOTE ENTRIES) FORM): FORM is compiled with the block-tag entries ENTRIES
  ;; visible first. A substituted local function whose body RETURNs from a block that the call site
  ;; hides behind a block of the same name (LOOP's NIL block) means the outer one.
  (setf (gethash '%restore-blocks h)
        (lambda (expr)
          (let ((*cstate* (cstate-with *cstate*
                            +cs-block-tags+ (append (cadr (cadr expr)) (cstate-block-tags)))))
            (compile-expr (caddr expr)))))
  ;; (%key-value IN DEFAULT): IN, or DEFAULT when IN is the absent marker. The
  ;; same as (IF (%KEY-ABSENT-P IN) DEFAULT IN), but known to be single-valued,
  ;; so the binding does not pay an UnwrapMv on every call.
  (setf (gethash '%key-value h)
        (lambda (expr)
          (let ((in (cadr expr)) (default (caddr expr))
                (use-in (gen-label "KEYIN")) (done (gen-label "KEYDONE")))
            (let ((*in-tail-position* nil) (*in-mv-context* nil))
              `(,@(compile-expr in)
                (:call "AbsentKey.Is")
                (:brfalse ,use-in)
                ,@(compile-for-single-value default)
                (:br ,done)
                (:label ,use-in)
                ,@(compile-expr in)
                (:label ,done))))))
  (setf (gethash '%call-key-shared h)
        (lambda (expr)
          (let ((da (compile-direct-call-args (cdr expr))))
            `(,@(cdr da)
              ,@(loop for tmp in (car da) collect `(:ldloc ,tmp))
              ;; A typed entry hands its caller's value mode on to the shared
              ;; body, whose first instruction takes it; nothing runs between.
              ,@(when (and *key-shared-takes-mode* *in-tail-position* (%mv-mode-local))
                  `(,@(%mv-mode-push) (:call "MultipleValues.PassMode")))
              (:call-key-shared)))))

  ;; Arithmetic
  (setf (gethash '+ h) (lambda (expr) (compile-add (cdr expr))))
  (setf (gethash '- h) (lambda (expr) (compile-sub (cdr expr))))
  (setf (gethash '* h) (lambda (expr) (compile-mul (cdr expr))))
  (setf (gethash '/ h) (lambda (expr) (compile-div (cdr expr))))

  ;; Comparison (N-arg: (< a b c) means (and (< a b) (< b c)))
  (setf (gethash '> h) (lambda (expr) (compile-nary-comparison (cdr expr) '> "Runtime.GreaterThan")))
  (setf (gethash '< h) (lambda (expr) (compile-nary-comparison (cdr expr) '< "Runtime.LessThan")))
  (setf (gethash '>= h) (lambda (expr) (compile-nary-comparison (cdr expr) '>= "Runtime.GreaterEqual")))
  ;; (%fixnum-ge-object counter limit) -- the DOTIMES loop test. The counter side
  ;; rides the raw int64 path (it is a declared-fixnum slot), the limit side stays
  ;; boxed, so a bignum count still compares correctly and no Fixnum is made per
  ;; iteration.
  (setf (gethash '%fixnum-ge-object h)
        (lambda (expr)
          `(,@(let ((*in-tail-position* nil) (*in-mv-context* nil))
                (compile-as-long (cadr expr)))
            ,@(compile-value-arg (caddr expr))
            (:call "Runtime.FixnumGeObject"))))
  (setf (gethash '<= h) (lambda (expr) (compile-nary-comparison (cdr expr) '<= "Runtime.LessEqual")))
  (setf (gethash '= h) (lambda (expr) (compile-nary-comparison (cdr expr) '= "Runtime.NumEqual")))
  ;; /= is the one comparison that is not transitive: (/= a b c) asks that all
  ;; three be pairwise distinct, so it cannot be chained the way < and = are, and
  ;; the N-ary entry takes the arguments as an array. Two arguments have nothing
  ;; pairwise about them -- (/= a b) is exactly (not (= a b)) -- so the binary
  ;; entry that has been sitting in the runtime unused takes them directly. The
  ;; array path cost 80 bytes on every call of the commonest arity: one
  ;; LispObject[] for the arguments and one Number[] inside the callee.
  (setf (gethash '/= h)
        (lambda (expr)
          (let ((args (cdr expr)))
            (if (= (length args) 2)
                (compile-binary-call args "Runtime.NumNotEqual" "/=")
                `(,@(compile-args-array args) (:call "Runtime.NumNotEqualN"))))))

  ;; Equality
  (setf (gethash 'eq h)
        (lambda (expr)
          ;; Against a literal that is never a number the comparison is by reference only.
          (compile-binary-call (cdr expr)
                               (if (and (= (length (cdr expr)) 2)
                                        (or (%eq-nonnumber-literal-p (second expr))
                                            (%eq-nonnumber-literal-p (third expr))))
                                   "Runtime.EqRef"
                                   "Runtime.Eq"))))
  (setf (gethash 'eql h)
        (lambda (expr)
          (or (and (= (length (cdr expr)) 2)
                   (or (%char-literal-operand (second expr)) (%char-literal-operand (third expr))
                       ;; A fixnum literal too: the last arm of (TYPEP x '(MEMBER 1 2)) and of an OR of EQLs.
                       (%int32-literal-operand (second expr)) (%int32-literal-operand (third expr)))
                   (%fused-value-form expr))
              (compile-binary-call (cdr expr) "Runtime.Eql"))))
  (setf (gethash 'equal h) (lambda (expr) (compile-binary-call (cdr expr) "Runtime.Equal")))
  (setf (gethash 'equalp h) (lambda (expr) (compile-binary-call (cdr expr) "Runtime.Equalp" "EQUALP")))

  ;; List ops
  (setf (gethash 'cons h) (lambda (expr) (compile-binary-call (cdr expr) "Runtime.MakeCons" "CONS")))
  (setf (gethash 'car h) (lambda (expr) (compile-unary-call (cdr expr) "Runtime.Car" "CAR")))
  (setf (gethash 'cdr h) (lambda (expr) (compile-unary-call (cdr expr) "Runtime.Cdr" "CDR")))
  (setf (gethash 'list h) (lambda (expr) (compile-list-call (cdr expr))))
  (setf (gethash 'list* h) (lambda (expr) (compile-list-star-call (cdr expr))))
  (setf (gethash '%check-sbit h)
        (lambda (expr) (compile-unary-call (cdr expr) "Runtime.CheckSimpleBitArray" "%CHECK-SBIT")))
  (dolist (name '(sbit bit))
    (let ((name name))
      (setf (gethash name h)
            (lambda (expr)
              (if (%bit-ref-form-p expr)
                  `(,@(compile-as-long expr) (:call "Fixnum.Make"))
                  (compile-named-call name (cdr expr)))))))
  (setf (gethash 'vector h) (lambda (expr) (compile-vector-call (cdr expr))))
  (setf (gethash 'append h) (lambda (expr) (compile-append (cdr expr))))
  ;; CHAR= CHAR< CHAR> CHAR<= CHAR>= of two or three operands (their value is T or NIL): a direct
  ;; call, not a lookup of the function by symbol and an Invoke. Other counts take the
  ;; variadic function. (CHAR= with two is handled where it always was.)
  (dolist (entry '((char= "Runtime.CharEq3" nil) (char< "Runtime.CharLt3" "Runtime.CharLt")
                   (char> "Runtime.CharGt3" "Runtime.CharGt") (char<= "Runtime.CharLe3" "Runtime.CharLe")
                   (char>= "Runtime.CharGe3" "Runtime.CharGe")))
    (let ((name (first entry)) (m3 (second entry)) (m2 (third entry)))
      (setf (gethash name h)
            (lambda (expr)
              (case (length (cdr expr))
                (3 (or (%fused-value-form expr)
                       (compile-ternary-call (cdr expr) m3 (symbol-name name))))
                (2 (if m2
                       (or (%fused-value-form expr)
                           (compile-binary-call (cdr expr) m2 (symbol-name name)))
                       (or (%fused-value-form expr)
                           (compile-named-call name (cdr expr)))))
                (t (compile-named-call name (cdr expr))))))))
  ;; CHAR/= CHAR-EQUAL CHAR-NOT-EQUAL of two operands, and EQL against a character literal, as a value
  ;; (the last form of an OR, a function's result, an argument): the same fused compare the test position
  ;; makes, with T or NIL after it, not a lookup of the function by symbol and an Invoke.
  (dolist (name '(char/= char-equal char-not-equal))
    (let ((name name))
      (setf (gethash name h)
            (lambda (expr)
              (or (and (= (length (cdr expr)) 2) (%fused-value-form expr))
                  (compile-named-call name (cdr expr)))))))
  ;; (GETF plist indicator [default]): a direct call, not a lookup of the function by symbol
  ;; and an Invoke with the entry's arity at each use.
  (setf (gethash 'getf h)
        (lambda (expr)
          (case (length (cdr expr))
            (2 (compile-binary-call (cdr expr) "Runtime.GetfNoDefault" "GETF"))
            (3 (compile-ternary-call (cdr expr) "Runtime.GetfDefault" "GETF"))
            (t (compile-static-program-error
                (format nil "GETF: wrong number of arguments: ~a (expected 2 to 3)" (length (cdr expr))))))))
  (setf (gethash 'length h)
        (lambda (expr)
          (let ((e (and (= (length expr) 2)
                        (array-backing-entry (list 'aref (second expr) 0)))))
            (if (and e (eq (%backing-arm-for e) :fast))
                `((:ldloc ,(third e)) (:ldlen) (:conv-i8) (:call "Fixnum.Make"))
                (compile-unary-call (cdr expr) "Runtime.Length" "LENGTH")))))
  (setf (gethash 'rplaca h) (lambda (expr) (compile-binary-call (cdr expr) "Runtime.Rplaca" "RPLACA")))
  (setf (gethash 'rplacd h) (lambda (expr) (compile-binary-call (cdr expr) "Runtime.Rplacd" "RPLACD")))
  (setf (gethash 'nreverse h) (lambda (expr) (compile-unary-call (cdr expr) "Runtime.Nreverse" "NREVERSE")))
  (setf (gethash 'nth h) (lambda (expr) (compile-binary-call (cdr expr) "Runtime.Nth" "NTH")))
  (setf (gethash 'nthcdr h) (lambda (expr) (compile-binary-call (cdr expr) "Runtime.Nthcdr" "NTHCDR")))
  (setf (gethash 'last h)
        (lambda (expr)
          (if (= (length (cdr expr)) 1)
              (compile-unary-call (cdr expr) "Runtime.Last" "LAST")
              (if (= (length (cdr expr)) 2)
                  (compile-binary-call (cdr expr) "Runtime.LastN" "LAST")
                  (compile-named-call 'last (cdr expr))))))
  (setf (gethash 'nconc h)
        (lambda (expr)
          (let ((args (cdr expr)))
            (case (length args)
              (0 (emit-nil))
              (1 (let ((*in-tail-position* nil) (*in-mv-context* nil)) (compile-expr (first args))))
              ;; 2-arg: direct Runtime.Nconc2 (semantics match the stdlib &rest
              ;; defun exactly): the dominant call shape, e.g. the liveness
              ;; analysis' (nconc writes reads). Unconditional inline, same
              ;; precedent as the rplacd/append handlers here (builtin handlers
              ;; don't consult notinline; only compiler macros do, CLHS 3.2.2.1.1).
              ;; NOTE: Runtime.Nconc2 is a different, COPYING helper (CLOS
              ;; method combination): NconcDestructive2 is the CL-semantics one.
              (2 (compile-binary-call args "Runtime.NconcDestructive2" "NCONC"))
              (t (compile-named-call 'nconc args))))))
  (setf (gethash 'copy-list h) (lambda (expr) (compile-unary-call (cdr expr) "Runtime.CopyList" "COPY-LIST")))
  (setf (gethash 'copy-seq h) (lambda (expr) (compile-unary-call (cdr expr) "Runtime.CopySeq" "COPY-SEQ")))
  (setf (gethash 'copy-tree h) (lambda (expr) (compile-unary-call (cdr expr) "Runtime.CopyTree" "COPY-TREE")))
  (setf (gethash 'copy-alist h) (lambda (expr) (compile-unary-call (cdr expr) "Runtime.CopyAlist" "COPY-ALIST")))
  (setf (gethash 'member h)
        (lambda (expr)
          (let ((n-args (length (cdr expr))) (args (cdr expr)))
            (cond
              ((< n-args 2)
               (compile-static-program-error
                (format nil "MEMBER: wrong number of arguments: ~a (expected at least 2)" n-args)))
              ((and (= n-args 4) (eq (third args) :test)
                    (let ((tf (fourth args)))
                      (and (consp tf) (eq (car tf) 'function) (eq (cadr tf) 'eq))))
               (compile-binary-call (list (first args) (second args)) "Runtime.MemberEq"))
              ;; (member x l :test #'eql) is the default test; with a character test,
              ;; the keyword parsing and the call through the function object are skipped.
              ((and (= n-args 4) (eq (third args) :test) (%member-test-name (fourth args)))
               (let ((name (%member-test-name (fourth args))))
                 (case name
                   (eql (compile-binary-call (list (first args) (second args)) "Runtime.Member" "MEMBER"))
                   (equal (compile-binary-call (list (first args) (second args)) "Runtime.MemberEqual" "MEMBER"))
                   (t (compile-ternary-call (list (first args) (second args)
                                                  (if (eq name 'char-equal) t nil))
                                            "Runtime.MemberChar")))))
              ((cddr args) (compile-named-call 'member args))
              (t (compile-binary-call args "Runtime.Member" "MEMBER"))))))

;;; POSITION / FIND on a literal simple string read a table built here.

(defun %position-literal-string (form)
  "The simple string FORM evaluates to at compile time, or NIL."
  (let ((form (fold-constant-symbol form)))
    (flet ((simple (s) (and (stringp s) (typep s 'simple-string) s)))
      (cond
        ((stringp form) (simple form))
        ((and (consp form) (eq (car form) 'quote)
              (consp (cdr form)) (null (cddr form)))
         (simple (cadr form)))
        ((and (consp form) (eq (car form) 'the)
              (consp (cdr form)) (consp (cddr form)) (null (cdddr form)))
         (%position-literal-string (caddr form)))
        ((and (symbolp form) form (not (eq form t)) (not (keywordp form))
              (let ((key (lookup-local form)))
                (and key (symbolp key) (get key 'literal-string))))
         (simple (get (lookup-local form) 'literal-string)))
        ((and (symbolp form) form (not (eq form t)) (not (keywordp form))
              (not (local-function-entry form))
              (not (nth-value 1 (lookup-symbol-macro form)))
              (constantp form) (boundp form))
         (simple (symbol-value form)))
        (t nil)))))

(defun %position-const-value (form)
  "FORM's constant value at compile time, or NIL and NIL."
  (let ((form (fold-constant-symbol form)))
    (cond
      ((or (null form) (eq form t) (keywordp form)
           (and (atom form) (not (symbolp form))))
       (values form t))
      ((and (consp form) (eq (car form) 'quote)
            (consp (cdr form)) (null (cddr form)))
       (values (cadr form) t))
      ((and (symbolp form) form (not (eq form t)) (not (keywordp form))
            (not (local-function-entry form))
            (not (nth-value 1 (lookup-symbol-macro form)))
            (constantp form) (boundp form))
       (values (symbol-value form) t))
      (t
       (let ((v (%const-index-value form)))
         (if (integerp v) (values v t) (values nil nil)))))))

(defun %position-test-kind (form)
  "1 for EQL, 2 for CHAR=, 3 for CHAR-EQUAL; NIL for any other test designator."
  (let ((name (cond
                ((and (consp form) (eq (car form) 'function)
                      (consp (cdr form)) (null (cddr form)))
                 (cadr form))
                ((and (consp form) (eq (car form) 'quote)
                      (consp (cdr form)) (null (cddr form)))
                 (cadr form)))))
    (when (and (symbolp name) name
               (not (local-function-entry name))
               (not (macrolet-shadowed-p name)))
      (case name
        (eql 1)
        (char= 2)
        (char-equal 3)))))

(defun %parse-literal-position-args (args)
  "ARGS as (ITEM SEQ STRING TEST START END FROM-END), or NIL."
  (when (and (consp args) (consp (cdr args)))
    (let ((item (first args))
          (seq (second args))
          (keys (cddr args))
          (str (%position-literal-string (second args))))
      (when (and str (evenp (length keys)))
        (let ((test 0) (start 0) (end nil) (from-end nil) (ok t)
              (have-test nil) (have-start nil) (have-end nil) (have-from-end nil))
          (loop for tail on keys by #'cddr
                for k = (first tail)
                for v = (second tail)
                do (let ((key (and (keywordp k) (symbol-name k))))
                     (cond
                       ((equal key "TEST")
                        (when have-test (setq ok nil))
                        (setq have-test t)
                        (let ((kind (%position-test-kind v)))
                          (if kind (setq test kind) (setq ok nil))))
                       ((equal key "START")
                        (when have-start (setq ok nil))
                        (setq have-start t)
                        (multiple-value-bind (val constp) (%position-const-value v)
                          (if (and constp (integerp val))
                              (setq start val)
                              (setq ok nil))))
                       ((equal key "END")
                        (when have-end (setq ok nil))
                        (setq have-end t)
                        (multiple-value-bind (val constp) (%position-const-value v)
                          (cond ((not constp) (setq ok nil))
                                ((null val))
                                ((integerp val) (setq end val))
                                (t (setq ok nil)))))
                       ((equal key "FROM-END")
                        (when have-from-end (setq ok nil))
                        (setq have-from-end t)
                        (multiple-value-bind (val constp) (%position-const-value v)
                          (if constp
                              (setq from-end (not (null val)))
                              (setq ok nil))))
                       (t (setq ok nil)))))
          (let* ((len (length str))
                 (end* (or end len)))
            (when (and ok
                       (<= 0 start len)
                       (<= start end* len)
                       (< len #xD800))
              (values item seq str test start end* from-end))))))))

(defun %literal-string-table (str test start end from-end)
  "A table: entry C is 1 + the index POSITION / FIND answer for C, or NUL."
  (let* ((limit (if (= test 3)
                    (max 256
                         (1+ (or (loop for i from start below end
                                       maximize (max (char-code (char str i))
                                                     (char-code (char-upcase (char str i)))
                                                     (char-code (char-downcase (char str i)))))
                                 0)))
                    (max 1
                         (1+ (or (loop for i from start below end
                                       maximize (char-code (char str i)))
                                 0))))))
    (when (<= limit 4096)
      (let ((table (make-string limit :initial-element (code-char 0))))
        (labels ((put (code value)
                 (when (and (< code limit)
                            (zerop (char-code (char table code))))
                   (setf (char table code) value)))
               (fill-one (i)
                 (let ((value (code-char (1+ i))))
                   (if (= test 3)
                       (loop for code below limit
                             when (char-equal (code-char code) (char str i))
                               do (put code value))
                       (put (char-code (char str i)) value)))))
          (if from-end
              (loop for i downfrom (1- end) to start do (fill-one i))
              (loop for i from start below end do (fill-one i))))
        table))))

(defun %ldb-field-plan (expr)
  "(%LDB-FIELD X SIZE POS) for EXPR = (LDB (BYTE SIZE POS) X) when X is a variable that is not statically
   a fixnum or an (unsigned-byte 64) slot, SIZE a literal up to 62 and POS a literal or a variable: the
   field of a possibly wide integer, read by Runtime.LdbField. NIL otherwise (the typed lanes and the
   shift-and-mask forms handle the rest)."
  (and (= (length (cdr expr)) 2)
       (not (local-function-entry 'ldb))
       (not (local-function-entry 'byte))
       (let ((spec (cadr expr)) (x (caddr expr)))
         (and (consp spec) (eq (car spec) 'byte) (= (length spec) 3)
              (symbolp x) x (not (eq x t)) (not (keywordp x))
              (not (nth-value 1 (lookup-symbol-macro x)))
              (not (fixnum-typed-p x))
              (not (u64-native-local-p x))
              (let ((size (fold-constant-symbol (second spec)))
                    (pos (fold-constant-symbol (third spec))))
                (and (typep size '(integer 0 62))
                     (not (eql pos 0))
                     (or (typep pos '(integer 1 1024))
                         (and (symbolp pos) pos (not (eq pos t)) (not (keywordp pos))
                              (not (nth-value 1 (lookup-symbol-macro pos)))))
                     (list '%ldb-field x size pos)))))))

(defun %ldb-sized-plan (expr)
  "(%LDB-SIZED SIZE POS X) for EXPR = (LDB (BYTE SIZE POS) X) when SIZE is not a literal (the literal SIZE cases
   are shifts and masks, or %LDB-FIELD, or the typed lanes): the field read by Runtime.LdbSized without making the byte specifier."
  (and (= (length (cdr expr)) 2)
       (not (local-function-entry 'ldb))
       (not (local-function-entry 'byte))
       (not (macrolet-shadowed-p 'ldb))
       (not (macrolet-shadowed-p 'byte))
       (let ((spec (cadr expr)))
         (and (consp spec) (eq (car spec) 'byte) (= (length spec) 3)
              (not (integerp (fold-constant-symbol (second spec))))
              (let ((s (gensym "SIZE")) (p (gensym "POS")) (v (gensym "X")))
                `(let* ((,s ,(second spec)) (,p ,(third spec)) (,v ,(caddr expr)))
                   ;; the guard names the sizes the mask is open-coded for (the shift and the mask
                   ;; are right for any integer); a wider field goes to Runtime.LdbSized
                   (if (and (typep ,s '(integer 0 62)) (typep ,p '(integer 0 62)))
                       (logand (ash ,v (- ,p)) (1- (ash 1 ,s)))
                       (%ldb-sized ,s ,p ,v))))))))

(defun %compile-literal-position-find (expr op)
  "Instructions for EXPR when it is POSITION / FIND on a literal string, else NIL."
  (unless *cross-compiling*
    (multiple-value-bind (item seq str test start end from-end)
        (%parse-literal-position-args (cdr expr))
      (when str
        (let ((table (%literal-string-table str test start end from-end)))
          (when table
            (let ((item-tmp (gen-local "POSITEM"))
                  (seq-tmp (gen-local "POSSEQ")))
              `((:declare-local ,item-tmp "LispObject")
                ,@(compile-value-arg item) (:stloc ,item-tmp)
                (:declare-local ,seq-tmp "LispObject")
                ,@(compile-value-arg seq) (:stloc ,seq-tmp)
                (:ldloc ,item-tmp)
                (:ldloc ,seq-tmp)
                ,@(compile-quoted table)
                (:castclass "LispString")
                (:ldc-i4 ,test)
                (:ldc-i4 ,start)
                (:ldc-i4 ,end)
                (:ldc-i4 ,(if from-end 1 0))
                (:call ,(if (eq op 'position)
                            "Runtime.PositionLiteralString"
                            "Runtime.FindLiteralString"))))))))))

  (dolist (op '(position find))
    (let ((op op))
      (setf (gethash op h)
            (lambda (expr)
              (or (%compile-literal-position-find expr op)
                  (let* ((args (cdr expr))
                         (tf (and (= (length args) 4) (eq (third args) :test) (fourth args)))
                         (test (and (consp tf) (eq (car tf) 'function) (consp (cdr tf)) (null (cddr tf))
                                    (not (local-function-entry (cadr tf)))
                                    (case (cadr tf)
                                      (eql "Eql")
                                      (equal "Equal")
                                      (equalp "Equalp")
                                      (char= "CharEq")
                                      (char-equal "CharEqual")))))
                    (if test
                        (compile-binary-call (list (first args) (second args))
                                             (concatenate 'string "Runtime."
                                                          (if (eq op 'position) "Position" "Find")
                                                          test))
                        (compile-named-call op args))))))))
  (setf (gethash 'assoc h)
        (lambda (expr)
          (let ((n-args (length (cdr expr))) (args (cdr expr)))
            (cond
              ((< n-args 2)
               (compile-static-program-error
                (format nil "ASSOC: wrong number of arguments: ~a (expected at least 2)" n-args)))
              ((and (= n-args 4) (eq (third args) :test)
                    (let ((tf (fourth args)))
                      (and (consp tf) (eq (car tf) 'function) (eq (cadr tf) 'eq))))
               (compile-binary-call (list (first args) (second args)) "Runtime.AssocEq"))
              ((cddr args) (compile-named-call 'assoc args))
              (t (compile-binary-call args "Runtime.Assoc" "ASSOC"))))))
  (setf (gethash 'cadr h) (lambda (expr) (compile-unary-call (cdr expr) "Runtime.Cadr" "CADR")))
  (setf (gethash 'cddr h) (lambda (expr) (compile-unary-call (cdr expr) "Runtime.Cddr" "CDDR")))
  (setf (gethash 'caar h) (lambda (expr) (compile-unary-call (cdr expr) "Runtime.Caar" "CAAR")))
  (setf (gethash 'cdar h) (lambda (expr) (compile-unary-call (cdr expr) "Runtime.Cdar" "CDAR")))
  (setf (gethash 'caddr h) (lambda (expr) (compile-unary-call (cdr expr) "Runtime.Caddr" "CADDR")))

  ;; List accessor aliases
  (setf (gethash 'first h) (lambda (expr) (compile-unary-call (cdr expr) "Runtime.Car" "FIRST")))
  (setf (gethash 'rest h) (lambda (expr) (compile-unary-call (cdr expr) "Runtime.Cdr" "REST")))
  (setf (gethash 'second h) (lambda (expr) (compile-unary-call (cdr expr) "Runtime.Cadr" "SECOND")))
  (setf (gethash 'third h) (lambda (expr) (compile-unary-call (cdr expr) "Runtime.Caddr" "THIRD")))

  ;; Type predicates
  (setf (gethash 'not h) (lambda (expr) (compile-unary-call (cdr expr) "Runtime.Not" "NOT")))
  (setf (gethash 'null h) (lambda (expr) (compile-unary-call (cdr expr) "Runtime.Not" "NULL")))
  (setf (gethash 'identity h)
        (lambda (expr)
          (if (and (consp (cdr expr)) (null (cddr expr))
                   (not (member 'identity *notinline-functions*))
                   (not (%global-notinline-p 'identity)))
              (let ((*in-tail-position* nil) (*in-mv-context* nil))
                (compile-for-single-value (cadr expr)))
              (compile-named-call 'identity (cdr expr)))))
  (setf (gethash 'atom h) (lambda (expr) (compile-unary-call (cdr expr) "Runtime.Atom" "ATOM")))
  (setf (gethash 'consp h) (lambda (expr) (compile-unary-call (cdr expr) "Runtime.Consp" "CONSP")))
  (setf (gethash 'endp h) (lambda (expr) (compile-unary-call (cdr expr) "Runtime.Endp" "ENDP")))
  (setf (gethash 'listp h) (lambda (expr) (compile-unary-call (cdr expr) "Runtime.Listp" "LISTP")))
  (setf (gethash 'numberp h) (lambda (expr) (compile-unary-call (cdr expr) "Runtime.Numberp")))
  (setf (gethash 'integerp h) (lambda (expr) (compile-unary-call (cdr expr) "Runtime.Integerp")))
  (setf (gethash 'symbolp h) (lambda (expr) (compile-unary-call (cdr expr) "Runtime.Symbolp")))
  (setf (gethash 'stringp h) (lambda (expr) (compile-unary-call (cdr expr) "Runtime.Stringp")))
  (setf (gethash 'characterp h) (lambda (expr) (compile-unary-call (cdr expr) "Runtime.Characterp")))
  (setf (gethash 'functionp h) (lambda (expr) (compile-unary-call (cdr expr) "Runtime.Functionp")))
  (setf (gethash 'rationalp h) (lambda (expr) (compile-unary-call (cdr expr) "Runtime.Rationalp")))
  (setf (gethash 'floatp h) (lambda (expr) (compile-unary-call (cdr expr) "Runtime.Floatp")))
  (setf (gethash 'complexp h) (lambda (expr) (compile-unary-call (cdr expr) "Runtime.Complexp")))
  (setf (gethash 'type-of h) (lambda (expr) (compile-unary-call (cdr expr) "Runtime.TypeOf")))
  (setf (gethash 'typep h) #'compile-typep-form)
  (setf (gethash 'vectorp h) (lambda (expr) (compile-unary-call (cdr expr) "Runtime.Vectorp")))
  (setf (gethash 'keywordp h) (lambda (expr) (compile-unary-call (cdr expr) "Runtime.Keywordp")))
  (setf (gethash 'hash-table-p h) (lambda (expr) (compile-unary-call (cdr expr) "Runtime.Hash_table_p")))
  (setf (gethash 'packagep h) (lambda (expr) (compile-unary-call (cdr expr) "Runtime.Packagep")))
  (setf (gethash 'subtypep h)
        (lambda (expr)
          (let ((args (cdr expr)))
            (cond
              ((%subtypep-constant-rewrite expr)
               (compile-expr (%subtypep-constant-rewrite expr)))
              ((= (length args) 3)
               (%tail-mode-call (compile-binary-call (list (first args) (second args)) "Runtime.SubtypepMv")))
              (t (%tail-mode-call (compile-binary-call args "Runtime.SubtypepMv")))))))

  ;; Array ops. When every index is statically fixnum-typed (e.g. an
  ;; Int64-slot loop counter), lower the indices as raw longs and call the
  ;; *L runtime variants: no per-access Fixnum boxing on either side.
  (setf (gethash 'svref h)
        (lambda (expr)
          (let ((args (cdr expr)))
            (if (and (= (length args) 2) (fixnum-long-lowerable-p (second args)))
                (compile-aref-native-index-call
                 (first args) (list (second args)) "Runtime.ArefL")
                (compile-binary-call args "Runtime.Aref")))))
  (setf (gethash 'aref h) #'compile-aref-form)
  (setf (gethash '%aref-set h) #'compile-%aref-set-form)
  ;; (%CHECKED-LONG X) compiled as a value is X.
  (setf (gethash '%checked-long h) (lambda (expr) (compile-expr (cadr expr))))
  (setf (gethash '%masked-long h) (lambda (expr) (compile-expr `(logand ,(cadr expr) ,(caddr expr)))))
  ;; ROW-MAJOR-AREF on a rank-1 array the compiler already knows is
  ;; numeric-backed (a declared local, or a structure accessor whose slot says
  ;; so) is that array's AREF, so it takes AREF's element path. Anything else
  ;; keeps the full call, which handles every rank.
  (setf (gethash 'row-major-aref h)
        (lambda (expr)
          (let ((args (cdr expr)))
            (cond ((numeric-array-aref-entry expr)
                   (compile-aref-form (cons 'aref (cdr expr))))
                  ;; Any other array: the direct entry, with a raw subscript when it lowers to one.
                  ((and (= (length args) 2) (not (local-function-entry 'row-major-aref)))
                   (if (fixnum-long-lowerable-p (second args))
                       (compile-aref-native-index-call (first args) (list (second args)) "Runtime.RowMajorArefL")
                       (compile-binary-call args "Runtime.RowMajorAref")))
                  (t (compile-named-call 'row-major-aref (cdr expr)))))))
  (setf (gethash '%set-row-major-aref h)
        (lambda (expr)
          (let ((args (cdr expr)))
            (if (and (= (length args) 3)
                     (numeric-array-aref-entry
                      (list 'row-major-aref (first args) (second args))))
                (compile-%aref-set-form (cons '%aref-set args))
                (if (and (= (length args) 3) (not (local-function-entry '%set-row-major-aref)))
                    (compile-ternary-call args "Runtime.RowMajorArefSet")
                    (compile-named-call '%set-row-major-aref args))))))
  (setf (gethash '%char-set h)
        (lambda (expr)
          (if (and (= (length (cdr expr)) 3) (fixnum-typed-p (third expr)))
              (compile-char-set-long (cdr expr))
              (compile-ternary-call (cdr expr) "Runtime.CharSet"))))
  ;; Fill-pointer operations on a vector: a direct call, not a lookup of the function by
  ;; symbol and an Invoke at each use.
  (setf (gethash 'fill-pointer h) (lambda (expr) (compile-unary-call (cdr expr) "Runtime.FillPointer" "FILL-POINTER")))
  (setf (gethash '%set-fill-pointer h) (lambda (expr) (compile-binary-call (cdr expr) "Runtime.SetFillPointer" "%SET-FILL-POINTER")))
  (setf (gethash 'array-has-fill-pointer-p h)
        (lambda (expr) (compile-unary-call (cdr expr) "Runtime.ArrayHasFillPointerP" "ARRAY-HAS-FILL-POINTER-P")))
  (setf (gethash 'adjustable-array-p h)
        (lambda (expr) (compile-unary-call (cdr expr) "Runtime.AdjustableArrayP" "ADJUSTABLE-ARRAY-P")))
  (setf (gethash 'vector-pop h) (lambda (expr) (compile-unary-call (cdr expr) "Runtime.VectorPop1" "VECTOR-POP")))
  (setf (gethash 'array-rank h) (lambda (expr) (compile-unary-call (cdr expr) "Runtime.ArrayRank1" "ARRAY-RANK")))
  (setf (gethash 'array-total-size h) (lambda (expr) (compile-unary-call (cdr expr) "Runtime.ArrayTotalSize1" "ARRAY-TOTAL-SIZE")))
  (setf (gethash 'array-dimension h) (lambda (expr) (compile-binary-call (cdr expr) "Runtime.ArrayDimension2" "ARRAY-DIMENSION")))
  (setf (gethash '%gethash-incf h) (lambda (expr) (compile-quaternary-call (cdr expr) "Runtime.GethashIncf")))
  (setf (gethash '%gethash-decf h) (lambda (expr) (compile-quaternary-call (cdr expr) "Runtime.GethashDecf")))
  (setf (gethash 'vector-push-extend h)
        (lambda (expr)
          (if (= (length (cdr expr)) 2)
              (compile-binary-call (cdr expr) "Runtime.VectorPushExtend2")
              (compile-named-call 'vector-push-extend (cdr expr)))))
  (setf (gethash 'vector-push h)
        (lambda (expr)
          (if (= (length (cdr expr)) 2)
              (compile-binary-call (cdr expr) "Runtime.VectorPush2")
              (compile-named-call 'vector-push (cdr expr)))))
  (setf (gethash '%set-symbol-value h) (lambda (expr) (compile-binary-call (cdr expr) "Runtime.SetSymbolValue")))

  ;; error
  (setf (gethash 'error h)
        (lambda (expr)
          `(,@(compile-args-array (cdr expr))
            (:call "Runtime.LispErrorFormat"))))

  ;; (%xref-scope 'name form): FORM's calls and variable uses are recorded for
  ;; NAME, as a DEFUN body's are for the function. Evaluated, it is FORM.
  (setf (gethash '%xref-scope h)
        (lambda (expr)
          (let ((key (second (second expr)))
                (form (third expr)))
            (if (or *cross-compiling* *xref-sink* (not *record-xref*))
                (compile-expr form)
                (let* ((*xref-caller* key)
                       (*xref-top-level-conses* nil)
                       (*xref-walked* nil)
                       (*xref-edges* '())
                       (*xref-uses* '())
                       (instrs (compile-expr form))
                       (note (xref-note-instrs)))
                  (if note (append note instrs) instrs))))))

  ;; locally: preserves top-level-ness (uses *compile-was-toplevel*)
  (setf (gethash 'locally h)
        (lambda (expr)
         (block %locally-handler
          (let ((rebound (%locally-array-rebinding expr)))
            (when rebound (return-from %locally-handler (compile-expr rebound))))
          (let ((*at-toplevel* *compile-was-toplevel*)
                ;; (locally (declare (optimize (safety N))) ...) sets the safety of its body.
                (*function-safety* (or (body-declared-safety (cdr expr)) *function-safety*))
                (*lexical-decl-frames* (%push-decl-frame :locally nil (cdr expr)))
                ;; (locally (declare (notinline f)) ...) extends the notinline set
                ;; for the body (CLHS 3.2.2.1.1).
                (*notinline-functions* (append (extract-notinline (cdr expr)) *notinline-functions*)))
            (multiple-value-bind (declared-specials real-body) (extract-specials (cdr expr))
              (when (compiling-at-safety-3-p)
                (let ((checks (%locally-free-type-checks (cdr expr))))
                  (when checks (setf real-body (append checks real-body)))))
              (if (null declared-specials)
                  (compile-progn real-body)
                  (let* ((*specials* (append declared-specials *specials*))
                         (*cstate* (cstate-with *cstate* +cs-locals+
                                     (remove-locals-shadowed-by declared-specials
                                                                (cstate-locals)))))
                    (compile-progn real-body))))))))

  ;; handler-case
  (setf (gethash 'handler-case h)
        (lambda (expr)
          (let* ((body-form (cadr expr))
                 (clauses (cddr expr))
                 (no-error-clause (find :no-error clauses :key #'car))
                 (error-clauses (remove :no-error clauses :key #'car)))
            (cond
              ;; Nothing to handle: the form cannot signal.
              ((and (null no-error-clause) (%no-signal-form-p body-form))
               (dolist (c clauses)
                 (when (and (consp c) (consp (cdr c)) (cadr c))
                   (check-binding-name (car (cadr c)) "HANDLER-CASE")))
               (compile-expr body-form))
              (no-error-clause
                (let* ((ne-lambda-list (cadr no-error-clause))
                       (ne-body (cddr no-error-clause))
                       (block-tag (gensym "HC-NO-ERROR"))
                       (wrapped-clauses
                         (mapcar (lambda (clause)
                                   (let ((type (car clause))
                                         (var-list (cadr clause))
                                         (clause-body (cddr clause)))
                                     `(,type ,var-list
                                       (return-from ,block-tag (progn ,@clause-body)))))
                                 error-clauses)))
                  (compile-expr
                   `(block ,block-tag
                      (multiple-value-call (lambda ,ne-lambda-list ,@ne-body)
                        (handler-case ,body-form ,@wrapped-clauses))))))
              (t (compile-handler-case body-form clauses))))))
  (setf (gethash 'handler-bind h) (lambda (expr) (compile-handler-bind (cadr expr) (cddr expr))))

  ;; restart-case / restart-bind / invoke-restart / find-restart / compute-restarts
  (setf (gethash 'restart-case h) (lambda (expr) (compile-restart-case (cadr expr) (cddr expr))))
  (setf (gethash 'restart-bind h) (lambda (expr) (compile-restart-bind (cadr expr) (cddr expr))))
  ;; Temps for the same reason as %MAKE-STRUCT below: an argument containing a
  ;; branch would otherwise run with the restart designator pending on the stack.
  (setf (gethash 'invoke-restart h)
        (lambda (expr)
          (let ((r-tmp (gen-local "IRRESTART")) (args-tmp (gen-local "IRARGS")))
            `((:declare-local ,r-tmp "LispObject")
              (:declare-local ,args-tmp "LispObject[]")
              ,@(compile-value-arg (cadr expr)) (:stloc ,r-tmp)
              ,@(compile-args-array (cddr expr)) (:stloc ,args-tmp)
              (:ldloc ,r-tmp) (:ldloc ,args-tmp)
              (:call "Runtime.InvokeRestart")))))
  (setf (gethash 'find-restart h)
        (lambda (expr)
          (if (= (length (cdr expr)) 1)
              (compile-unary-call (cdr expr) "Runtime.FindRestart")
              `(,@(compile-args-array (cdr expr)) (:call "Runtime.FindRestartN")))))
  (setf (gethash 'compute-restarts h)
        (lambda (expr)
          (if (null (cdr expr))
              '((:call "Runtime.ComputeRestarts"))
              `(,@(compile-args-array (cdr expr)) (:call "Runtime.ComputeRestartsN")))))

  ;; signal / warn
  (setf (gethash 'signal h)
        (lambda (expr)
          (if (= (length (cdr expr)) 1)
              (compile-unary-call (cdr expr) "Runtime.LispSignal")
              `(,@(compile-args-array (cdr expr)) (:call "Runtime.LispSignalFormat")))))
  (setf (gethash 'warn h)
        (lambda (expr)
          (if (= (length (cdr expr)) 1)
              (compile-unary-call (cdr expr) "Runtime.LispWarn")
              `(,@(compile-args-array (cdr expr)) (:call "Runtime.LispWarnFormat")))))

  ;; Struct primitives
  ;; Both operands go through temps, like FORMAT and OPEN above and for the same
  ;; reason: the slot values are compiled between the type name being pushed and
  ;; the call, and a slot value is arbitrary user code. One containing a branch
  ;; (a LOOP, a COND, an inlined call) makes the pushed name pending across a
  ;; join label, which is IL the verifier rejects -- coalton hit it with
  ;; (make-node-body :nodes (loop ...) :last-node ...), and the failure surfaced
  ;; only when the method was first CALLED, as "invalid program".
  (setf (gethash '%make-struct h)
        (lambda (expr)
          (let ((name-tmp (gen-local "MKSNAME")) (slots-tmp (gen-local "MKSSLOTS"))
                (raw-plan (%make-struct-raw-plan expr)))
           (cond
            (raw-plan (%compile-make-struct-raw expr raw-plan))
            ((null (cddr expr))
             `(,@(compile-value-arg (cadr expr)) (:call "Runtime.MakeStruct0")))
            ((<= 1 (length (cddr expr)) 4)
             (let ((tmps (loop repeat (length (cddr expr)) collect (gen-local "MKSV"))))
               `((:declare-local ,name-tmp "LispObject")
                 ,@(compile-value-arg (cadr expr)) (:stloc ,name-tmp)
                 ,@(loop for v in (cddr expr) for tmp in tmps
                         append `((:declare-local ,tmp "LispObject")
                                  ,@(compile-value-arg v) (:stloc ,tmp)))
                 (:ldloc ,name-tmp)
                 ,@(loop for tmp in tmps collect `(:ldloc ,tmp))
                 (:call ,(format nil "Runtime.MakeStruct~D" (length tmps))))))
            (t
             `((:declare-local ,name-tmp "LispObject")
               (:declare-local ,slots-tmp "LispObject[]")
               ,@(compile-value-arg (cadr expr)) (:stloc ,name-tmp)
               ,@(compile-args-array (cddr expr)) (:stloc ,slots-tmp)
               (:ldloc ,name-tmp) (:ldloc ,slots-tmp)
               (:call "Runtime.MakeStruct")))))))
  ;; (%check-slot-type VALUE TYPE STRUCT SLOT) -- the declared type of a
  ;; structure slot, checked where the value is stored. Compiles to just the
  ;; value under (safety 0): a violated declaration is undefined (CLHS 3.3.1),
  ;; and safety 0 is where the writer asked not to be checked. The interpreter
  ;; has no per-function policy and always checks, which is the same licence
  ;; read the other way. Elided too when the value is statically of the slot's
  ;; type (%SLOT-STORE-VALUE-OF-TYPE-P): the check could not fail.
  (setf (gethash (quote %check-slot-type) h)
        (lambda (expr)
          (let ((val (first (cdr expr))))
            (if (or (compiling-at-safety-0-p)
                    (let ((ty (second (cdr expr))))
                      (and (consp ty) (eq (car ty) 'quote)
                           (%slot-store-value-of-type-p val (cadr ty)))))
                ;; Nil, not the value: this form is only ever emitted as a
                ;; STATEMENT (see %SLOT-CHECK-STMT), so a pop follows it, and
                ;; (ldsfld Nil.Instance) (pop) is peephole P4 -- the pair
                ;; disappears and the elided check costs nothing at all.
                ;; Compiling the value here instead left a load and a pop
                ;; behind, two instructions per typed store, which is what
                ;; make il-parity caught.
                (emit-nil)
                (let ((call `(,@(let ((*in-tail-position* nil) (*in-mv-context* nil))
                                  `(,@(compile-value-arg val)
                                    ,@(compile-value-arg (second (cdr expr)))
                                    ,@(compile-value-arg (third (cdr expr)))
                                    ,@(compile-value-arg (fourth (cdr expr)))))
                              (:call "Runtime.CheckSlotType")))
                      (ty (let ((q (second (cdr expr))))
                            (and (consp q) (eq (car q) 'quote) (cadr q)))))
                  (if (%slot-inline-test-form val ty)
                      ;; The test says yes for every value of the type, and
                      ;; CheckSlotType then could not fail; a no goes to it.
                      (let ((ok (gen-label "SCOK")))
                        `(,@(let ((*in-tail-position* nil) (*in-mv-context* nil))
                              (compile-boolean-branch (%slot-inline-test-form val ty) ok t))
                          ,@call (:pop)
                          (:label ,ok)
                          ,@(emit-nil)))
                      call))))))
  ;; (%check-simple-decl VAR 'SPEC) -- inserted by INSERT-SIMPLE-DECL-CHECKS
  ;; after the declarations of a binding form: VAR was declared SPEC, a SIMPLE-*
  ;; array type, so a non-simple array in it is a TYPE-ERROR. Only ever a
  ;; statement, so the elided cases compile to NIL, whose load and pop peephole
  ;; P4 removes. Elided under (safety 0), where the declaration is trusted, and
  ;; when VAR's storage is hoisted, whose fetch makes the same test itself.
  (setf (gethash '%check-simple-decl h)
        (lambda (expr)
          (let ((var (second expr))
                (spec (second (third expr))))
            (if (or (compiling-at-safety-0-p)
                    (%hoisted-backing-entry-p var))
                (emit-nil)
                (let ((ok (gen-label "SDOK"))
                      (*in-tail-position* nil)
                      (*in-mv-context* nil))
                  `(,@(compile-expr var)
                    (:call "Runtime.IsNonSimpleArray")
                    (:brfalse ,ok)
                    ,@(compile-expr var)
                    ,@(compile-quoted-cached spec)
                    (:ldstr ,(symbol-name var))
                    (:call "Runtime.SignalDeclaredNotSimple")
                    (:label ,ok)
                    ,@(emit-nil)))))))
;; (%tco-checks-done): follows the entry's parameter checks. A label here, where
;; a self tail call whose arguments are known to be of the checked types loops
;; to, so it does not check them again.
  (setf (gethash '%tco-checks-done h)
        (lambda (expr)
          (declare (ignore expr))
          (let ((tl (cstate-tco-loop-label)) (e (cstate-tco-checked)))
            (if (and tl (not (cstate-tco-in-try-catch)))
                (let ((label (gen-label "TCOCHK")))
                  (setf *cstate*
                        (cstate-with *cstate* +cs-tco-checked+
                                     (list* tl label (and e (eq (car e) tl) (cddr e)))))
                  `((:label ,label) ,@(emit-nil)))
                (emit-nil)))))
;; (%check-arg-decl VAR 'SPEC [PROVEN]): VAR was declared SPEC on entry. PROVEN:
;; the body never assigns VAR, so after the check VAR is known to be of SPEC.
  (setf (gethash '%check-arg-decl h)
        (lambda (expr)
          (let ((var (second expr))
                (spec (second (third expr))))
            (if (compiling-at-safety-0-p)
                (emit-nil)
                (let ((*in-tail-position* nil) (*in-mv-context* nil))
                  ;; The rest of the body is compiled in the extent of the
                  ;; binding of *CSTATE* this check is compiled in.
                  (let ((key (lookup-local var)))
                    (when (and key (fourth expr))
                      (setf *cstate*
                            (cstate-with *cstate* +cs-proven-type-locals+
                                         (acons key spec (cstate-proven-type-locals)))))
                    (let ((tl (cstate-tco-loop-label)) (e (cstate-tco-checked)))
                      (when tl
                        (setf *cstate*
                              (cstate-with *cstate* +cs-tco-checked+
                                           (if (and e (eq (car e) tl))
                                               (list* tl nil (acons key spec (cddr e)))
                                               (list* tl nil (acons key spec nil))))))))
                  `(,@(%arg-check-instrs var spec) ,@(emit-nil)))))))
  ;; (%STRUCT-INCF OBJ IDX DELTA 'TYPE 'INFO) / %STRUCT-DECF: INCF / DECF of a FIXNUM slot, one call.
  (dolist (entry '((%struct-incf . "Runtime.StructIncf") (%struct-decf . "Runtime.StructDecf")))
    (let ((name (car entry)) (method (cdr entry)))
      (setf (gethash name h)
            (lambda (expr)
              (destructuring-bind (obj idx delta type info) (cdr expr)
                (flet ((unq (q) (if (and (consp q) (eq (car q) 'quote)) (cadr q) q)))
                  (let ((mask (and (integerp idx) (symbolp (unq type)) (unq type) (%struct-known-mask (unq type)))))
                    (if (and mask (logtest mask #x60) (fixnum-typed-p delta))
                        ;; A fixnum delta, the structure's raw slots in its fields: the cell updated in place, no boxes
                        ;; for the index and the delta (Runtime.StructIncfK).
                        `(,@(let ((*in-tail-position* nil) (*in-mv-context* nil))
                              `(,@(compile-value-arg obj)
                                (:ldc-i4 ,idx)
                                ,@(compile-as-long delta)))
                          ,@(compile-quoted (unq type))
                          (:ldc-i4 ,mask)
                          ,@(compile-quoted (unq info))
                          (:call ,(if (string= method "Runtime.StructIncf") "Runtime.StructIncfK" "Runtime.StructDecfK")))
                        `(,@(let ((*in-tail-position* nil) (*in-mv-context* nil))
                              `(,@(compile-value-arg obj)
                                ,@(compile-value-arg idx)
                                ,@(compile-value-arg delta)))
                          ,@(compile-quoted (unq type))
                          ,@(compile-quoted (unq info))
                          (:call ,method))))))))))
  (setf (gethash '%struct-ref h)
        (lambda (expr)
          (let ((obj (first (cdr expr))) (idx (second (cdr expr))))
            (if (integerp idx)
                (%compile-struct-read obj idx (%struct-check-name (fourth expr)))
                (compile-binary-call (list obj idx) "Runtime.StructRef")))))
  (setf (gethash '%struct-set h)
        (lambda (expr)
          (let ((obj (first (cdr expr))) (idx (second (cdr expr))) (val (third (cdr expr)))
                (type (%struct-check-name (fifth expr)))
                (owner (%struct-owner-name (fifth expr))))
            (if (integerp idx)
                (if (and (double-float-typed-p val) (not (fixnum-typed-p val)))
                    ;; A double-typed value into a slot whose storage is a raw
                    ;; double: no box either way. StructSetD falls back when the
                    ;; slot turns out not to be raw, so this is safe to emit
                    ;; whenever the VALUE is a double.
                    (let ((hit (struct-backing-entry obj idx type))
                          (result (%struct-raw-store-result val '((:newobj "DoubleFloat")))))
                      (if (and hit (eql (cddr hit) 1))
                          `(,@(%struct-backing-write
                               hit obj idx
                               (let ((*in-tail-position* nil) (*in-mv-context* nil))
                                 (compile-as-double val))
                               type)
                            ,@result)
                          `(,@(compile-struct-object obj type)
                            (:ldc-i4 ,idx)
                            ,@(let ((*in-tail-position* nil) (*in-mv-context* nil))
                                (compile-as-double val))
                            ,@(%raw-struct-call "Runtime.StructSetD" owner)
                            ,@result)))
                (if (and (single-float-typed-p val) (not (fixnum-typed-p val)))
                    ;; A single-typed value: StructSetF stores its bits into a
                    ;; raw single-float slot and falls back to the boxed store
                    ;; otherwise, like StructSetD.
                    (let ((hit (struct-backing-entry obj idx type))
                          (result (%struct-raw-store-result val '((:newobj "SingleFloat")))))
                      (if (and hit (eql (cddr hit) 2))
                          `(,@(%struct-backing-write
                               hit obj idx
                               (let ((*in-tail-position* nil) (*in-mv-context* nil))
                                 (compile-as-single val))
                               type)
                            ,@result)
                          `(,@(compile-struct-object obj type)
                            (:ldc-i4 ,idx)
                            ,@(let ((*in-tail-position* nil) (*in-mv-context* nil))
                                (compile-as-single val))
                            ,@(%raw-struct-call "Runtime.StructSetF" owner)
                            ,@result)))
                (if (u64-native-local-p val)
                    `(,@(compile-struct-object obj type)
                      (:ldc-i4 ,idx)
                      (:ldloc ,(u64-native-local-p val))
                      ,@(%raw-struct-call "Runtime.StructSetU64" owner)
                      ,@(%struct-raw-store-result val '((:call "Runtime.BoxU64"))))
                (if (fixnum-typed-p val)
                    ;; Fixnum value: store the raw long. The box the ordinary path
                    ;; makes for the call was the entire allocation of a
                    ;; struct-writing loop. Fixnum.Make here re-boxes for the SETF
                    ;; value, and in statement position the peephole removes it.
                    (let ((hit (struct-backing-entry obj idx type))
                          (result (%struct-raw-store-result val '((:call "Fixnum.Make")))))
                      (if (and hit (eql (cddr hit) 0))
                          `(,@(%struct-backing-write
                               hit obj idx
                               (let ((*in-tail-position* nil) (*in-mv-context* nil))
                                 (compile-as-long val))
                               type)
                            ,@result)
                          `(,@(compile-struct-object obj type)
                            (:ldc-i4 ,idx)
                            ,@(let ((*in-tail-position* nil) (*in-mv-context* nil))
                                (compile-as-long val))
                            ,@(%raw-struct-call "Runtime.StructSetL" owner)
                            ,@result)))
                `(,@(let ((*in-tail-position* nil) (*in-mv-context* nil))
                      (compile-expr obj))
                  (:ldc-i4 ,idx)
                  ,@(let ((*in-tail-position* nil) (*in-mv-context* nil))
                      (compile-expr val))
                  ,@(if type
                        (let ((mask (%struct-known-mask type)))
                          (if mask
                              `(,@(compile-quoted type) (:ldc-i4 ,mask)
                                (:call "Runtime.StructSetITMasked"))
                              `(,@(compile-quoted type) (:call "Runtime.StructSetIT"))))
                        '((:call "Runtime.StructSetI"))))))))
                `(,@(let ((*in-tail-position* nil) (*in-mv-context* nil))
                      `(,@(compile-value-arg obj)
                        ,@(compile-value-arg idx)
                        ,@(compile-value-arg val)))
                  (:call "Runtime.StructSet"))))))
  (setf (gethash '%struct-typep h) (lambda (expr) (compile-binary-call (cdr expr) "Runtime.StructTypep")))
  (setf (gethash '%map1-fast h) (lambda (expr) (compile-ternary-call (cdr expr) "Runtime.Map1Fast")))
  (setf (gethash '%copy-struct h) (lambda (expr) (compile-unary-call (cdr expr) "Runtime.CopyStruct")))

  ;; CLOS primitives
  (setf (gethash '%make-class h)
        (lambda (expr)
          `(,@(compile-value-arg (second expr))
            ,@(compile-value-arg (third expr))
            ,@(compile-value-arg (fourth expr))
            (:call "Runtime.MakeClass"))))
  (setf (gethash '%make-class-full h)
        (lambda (expr)
          `(,@(compile-value-arg (second expr))
            ,@(compile-value-arg (third expr))
            ,@(compile-value-arg (fourth expr))
            ,@(compile-value-arg (fifth expr))
            (:call "Runtime.MakeClassFull"))))
  (setf (gethash '%make-class-full-options h)
        (lambda (expr)
          `(,@(compile-value-arg (second expr))
            ,@(compile-value-arg (third expr))
            ,@(compile-value-arg (fourth expr))
            ,@(compile-value-arg (fifth expr))
            ,@(compile-value-arg (sixth expr))
            (:call "Runtime.MakeClassFullOptions"))))
  (setf (gethash '%make-slot-def h)
        (lambda (expr)
          `(,@(compile-value-arg (second expr))
            ,@(compile-value-arg (third expr))
            ,@(compile-value-arg (fourth expr))
            (:call "Runtime.MakeSlotDef"))))
  (setf (gethash '%make-slot-def-with-allocation h)
        (lambda (expr)
          `(,@(compile-value-arg (second expr))
            ,@(compile-value-arg (third expr))
            ,@(compile-value-arg (fourth expr))
            ,@(compile-value-arg (fifth expr))
            (:call "Runtime.MakeSlotDefWithAllocation"))))
  ;; (%slot-def-raw-options slotd options-plist) -> slotd
  ;; Attaches the canonical slot-option plist for DIRECT-SLOT-DEFINITION-CLASS dispatch
  ;; under a custom metaclass; returns the slotd so it wraps %make-slot-def transparently.
  (setf (gethash '%slot-def-raw-options h)
        (lambda (expr)
          `(,@(compile-value-arg (second expr))
            ,@(compile-value-arg (third expr))
            (:call "Runtime.SetSlotDefRawOptions"))))
  ;; (%slot-def-attrs slotd readers writers type initform) -> slotd
  ;; Carries the introspectable slot attributes DEFCLASS parses (reader/writer
  ;; names, declared type, the initform as source, the documentation) onto the
  ;; slot definition.
  (setf (gethash '%slot-def-attrs h)
        (lambda (expr)
          `(,@(compile-value-arg (second expr))
            ,@(compile-value-arg (third expr))
            ,@(compile-value-arg (fourth expr))
            ,@(compile-value-arg (fifth expr))
            ,@(compile-value-arg (sixth expr))
            (:call "Runtime.SetSlotDefAttrs"))))
  ;; (%slot-def-doc slotd documentation) -> slotd
  ;; Its own call rather than a sixth argument above: a compiled FASL names the
  ;; runtime method it calls, so widening that signature stops every FASL built
  ;; before the change from loading.
  (setf (gethash '%slot-def-doc h)
        (lambda (expr)
          `(,@(compile-value-arg (second expr))
            ,@(compile-value-arg (third expr))
            (:call "Runtime.SetSlotDefDocumentation"))))
  (setf (gethash '%register-class h) (lambda (expr) (compile-unary-call (cdr expr) "Runtime.RegisterClass")))
  (setf (gethash '%set-class-default-initargs h)
        (lambda (expr)
          `(,@(compile-value-arg (second expr))
            ,@(compile-value-arg (third expr))
            (:call "Runtime.SetClassDefaultInitargs"))))
  (setf (gethash '%with-default-initargs h)
        (lambda (expr)
          `(,@(compile-value-arg (second expr))
            ,@(compile-value-arg (third expr))
            (:call "Runtime.WithDefaultInitargs"))))
  (setf (gethash 'find-class h)
        (lambda (expr)
          (if (null (cddr expr))
              (compile-unary-call (cdr expr) "Runtime.FindClass")
              (compile-named-call 'find-class (cdr expr)))))
  (setf (gethash '%find-class-or-nil h) (lambda (expr) (compile-unary-call (cdr expr) "Runtime.FindClassOrNil")))
  (setf (gethash 'class-of h) (lambda (expr) (compile-unary-call (cdr expr) "Runtime.ClassOf")))
  (setf (gethash 'find-class h)
        (lambda (expr)
          (if (= (length (cdr expr)) 1)
              (compile-unary-call (cdr expr) "Runtime.FindClassDirect")
              (compile-named-call (car expr) (cdr expr)))))
  (setf (gethash 'class-name h)
        (lambda (expr)
          (if (= (length (cdr expr)) 1)
              (compile-unary-call (cdr expr) "Runtime.ClassNameFast")
              (compile-named-call (car expr) (cdr expr)))))
  (setf (gethash 'boundp h) (lambda (expr) (compile-unary-call (cdr expr) "Runtime.Boundp")))
  ;; (parse-integer s) with no keywords and the :START/:END shape are direct calls;
  ;; any other keyword list takes the ordinary call.
  (setf (gethash 'parse-integer h)
        (lambda (expr)
          (let ((code (or (%compile-parse-integer-start-end (cdr expr))
                         (%compile-parse-integer-start-end-junk (cdr expr))
                         (%compile-parse-integer-single-keyword (cdr expr))
                         (%compile-parse-integer-keywords (cdr expr))
                         (and (= (length (cdr expr)) 1)
                              (compile-unary-call (cdr expr) "Runtime.ParseInteger1")))))
            (if code
                (%tail-mode-call code)
                (compile-named-call (car expr) (cdr expr))))))
  (setf (gethash 'fboundp h) (lambda (expr) (compile-unary-call (cdr expr) "Runtime.FboundpDirect")))
  (setf (gethash 'symbol-plist h) (lambda (expr) (compile-unary-call (cdr expr) "Runtime.SymbolPlistDirect")))
  (setf (gethash 'symbol-function h) (lambda (expr) (compile-unary-call (cdr expr) "Runtime.SymbolFunction")))
  (setf (gethash 'symbol-value h) (lambda (expr) (compile-unary-call (cdr expr) "Runtime.SymbolValue")))
  (setf (gethash 'fdefinition h) (lambda (expr) (compile-unary-call (cdr expr) "Runtime.Fdefinition")))
  (setf (gethash '%getenv h) (lambda (expr) (compile-unary-call (cdr expr) "Runtime.Getenv")))
  (setf (gethash 'slot-value h)
        (lambda (expr)
          (let ((name (caddr expr)))
            (if (and (not *cross-compiling*)
                     (= (length expr) 3)
                     (consp name) (eq (car name) 'quote) (consp (cdr name)) (null (cddr name))
                     (symbolp (cadr name)) (symbol-package (cadr name)))
                `(,@(let ((*in-tail-position* nil) (*in-mv-context* nil))
                      (compile-expr (cadr expr)))
                  (:slot-value-ic ,(symbol-name (cadr name))
                                  ,(%package-physical-name (symbol-package (cadr name)))))
                (compile-binary-call (cdr expr) "Runtime.SlotValue")))))
  (setf (gethash 'slot-exists-p h)
        (lambda (expr)
          (if (= (length (cdr expr)) 2)
              (compile-binary-call (cdr expr) "Runtime.SlotExistsForm")
              (compile-named-call (car expr) (cdr expr)))))
  (setf (gethash 'slot-boundp h)
        (lambda (expr)
          (let ((name (caddr expr)))
            (if (and (not *cross-compiling*)
                     (= (length expr) 3)
                     (consp name) (eq (car name) 'quote) (consp (cdr name)) (null (cddr name))
                     (symbolp (cadr name)) (symbol-package (cadr name)))
                `(,@(let ((*in-tail-position* nil) (*in-mv-context* nil))
                      (compile-expr (cadr expr)))
                  (:slot-boundp-ic ,(symbol-name (cadr name))
                                   ,(%package-physical-name (symbol-package (cadr name)))))
                (compile-binary-call (cdr expr) "Runtime.SlotBoundp")))))
  (setf (gethash '%set-slot-value h)
        (lambda (expr)
          ;; Pre-evaluate obj/slot/value into temps so the stack is empty while
          ;; each is compiled. Pushing them inline would leave obj+slot on the
          ;; stack during the value's evaluation, which is invalid CIL if the
          ;; value contains a try block (e.g. (setf (slot-value o 's)
          ;; (loop ... being each hash-value ...)) or a handler-case value).
          (let* ((da (compile-direct-call-args (cdr expr)))
                 (temps (car da))
                 (eval-instrs (cdr da))
                 (name (caddr expr)))
            (if (and (not *cross-compiling*)
                     (= (length expr) 4)
                     (consp name) (eq (car name) 'quote) (consp (cdr name)) (null (cddr name))
                     (symbolp (cadr name)) (symbol-package (cadr name)))
                ;; (setf (slot-value obj 'name) v): the per-site cache of SLOT-VALUE-IC, written through.
                `(,@eval-instrs
                  (:ldloc ,(first temps))
                  (:ldloc ,(third temps))
                  (:slot-value-set-ic ,(symbol-name (cadr name))
                                      ,(%package-physical-name (symbol-package (cadr name)))))
                `(,@eval-instrs
                  ,@(loop for tmp in temps append `((:ldloc ,tmp)))
                  (:call "Runtime.SetSlotValue"))))))
  (setf (gethash '%allocate-instance h) (lambda (expr) (compile-unary-call (cdr expr) "Runtime.MakeInstanceRaw")))
  (setf (gethash '%slot-exists-p h) (lambda (expr) (compile-binary-call (cdr expr) "Runtime.SlotExists")))
  (setf (gethash '%change-class h) (lambda (expr) `(,@(compile-args-array (cdr expr)) (:call "Runtime.ChangeClass"))))

  ;; GF primitives
  (setf (gethash '%make-gf h) (lambda (expr) (compile-binary-call (cdr expr) "Runtime.MakeGF")))
  (setf (gethash '%register-gf h) (lambda (expr) (compile-binary-call (cdr expr) "Runtime.RegisterGF")))
  (setf (gethash '%set-method-combination h) (lambda (expr) (compile-binary-call (cdr expr) "Runtime.SetMethodCombination")))
  (setf (gethash '%set-method-combination-order h) (lambda (expr) (compile-binary-call (cdr expr) "Runtime.SetMethodCombinationOrder")))
  (setf (gethash '%set-method-combination-args h) (lambda (expr) (compile-binary-call (cdr expr) "Runtime.SetMethodCombinationArgs")))
  (setf (gethash '%set-gf-lambda-list-info h) (lambda (expr) `(,@(compile-args-array (cdr expr)) (:call "Runtime.SetGFLambdaListInfo"))))
  (setf (gethash '%set-method-lambda-list-info h) (lambda (expr) `(,@(compile-args-array (cdr expr)) (:call "Runtime.SetMethodLambdaListInfo"))))
  (setf (gethash '%find-gf h) (lambda (expr) (compile-unary-call (cdr expr) "Runtime.FindGF")))
  (setf (gethash '%clear-defgeneric-inline-methods h) (lambda (expr) (compile-unary-call (cdr expr) "Runtime.ClearDefgenericInlineMethods")))
  (setf (gethash '%mark-defgeneric-inline-method h) (lambda (expr) (compile-binary-call (cdr expr) "Runtime.MarkDefgenericInlineMethod")))
  (setf (gethash '%make-method h)
        (lambda (expr)
          `(,@(compile-value-arg (second expr))
            ,@(compile-value-arg (third expr))
            ,@(compile-value-arg (fourth expr))
            (:call "Runtime.MakeMethod"))))
  (setf (gethash '%add-method h) (lambda (expr) (compile-binary-call (cdr expr) "Runtime.AddMethodProtocol")))
  (setf (gethash '%gf-methods h) (lambda (expr) (compile-unary-call (cdr expr) "Runtime.GetGFMethods")))
  (setf (gethash '%method-specializers h) (lambda (expr) (compile-unary-call (cdr expr) "Runtime.MethodSpecializers")))
  (setf (gethash '%method-qualifiers h) (lambda (expr) (compile-unary-call (cdr expr) "Runtime.MethodQualifiers")))
  (setf (gethash '%method-function h) (lambda (expr) (compile-unary-call (cdr expr) "Runtime.MethodFunction")))
  (setf (gethash (quote call-next-method) h)
        (lambda (expr)
          ;; No arguments means "the same arguments", which the loose entry can
          ;; pass along without materialising them into an array.
          (if (cdr expr)
              `(,@(compile-args-array (cdr expr))
                (:call ,(if (compiling-at-safety-3-p) "Runtime.CallNextMethod" "Runtime.CallNextMethodUnchecked")))
              (quote ((:call "Runtime.CallNextMethodLoose"))))))
  (setf (gethash 'next-method-p h)
        (lambda (expr)
          (if (cdr expr)
              `((:ldstr ,(format nil "NEXT-METHOD-P was called with ~D argument~:P; accepts exactly 0."
                                 (length (cdr expr))))
                (:call "Runtime.ProgramError"))
              '((:call "Runtime.NextMethodP")))))
  ;; defmethod-body capture intrinsics: return THIS invocation's cnm/nmp closures
  ;; from thread-local storage. Used in place of (symbol-function 'call-next-method).
  (setf (gethash '%captured-call-next-method h)
        (lambda (expr) (declare (ignore expr))
          `((:call ,(if (compiling-at-safety-3-p) "Runtime.CapturedCnm" "Runtime.CapturedCnmUnchecked")))))
  (setf (gethash '%captured-next-method-p h)
        (lambda (expr) (declare (ignore expr)) '((:call "Runtime.CapturedNmp"))))
  (setf (gethash '%make-instance-with-initargs h)
        (lambda (expr)
          ;; Evaluate the class into a temp FIRST so the stack is empty while
          ;; compile-args-array pre-evaluates the initarg values. An initarg value
          ;; containing a tagbody (loop/dolist: which emit :LEAVE and labels that
          ;; require an empty CIL stack) was otherwise compiled with the class still
          ;; on the stack, producing an unbalanced (stack-underflow) method; invalid
          ;; CIL, e.g. cl-ppcre's (make-instance 'alternation :choices (loop ... collect
          ;; ...)). A plain call (list/mapcar) never hit this because it loads nothing
          ;; before its args.
          (let ((class-tmp (gen-local "MI-CLASS"))
                (args-tmp (gen-local "MI-ARGS"))
                (initargs (cddr expr)))
            (if (and (evenp (length initargs)) (<= (length initargs) 24)
                     (loop for (k nil) on initargs by #'cddr
                           always (and (keywordp k) k)))
                ;; Up to twelve literal keywords (or none): the pairs travel as arguments, no
                ;; argument array (the runtime falls back to the array path itself).
                (let* ((n (/ (length initargs) 2))
                       (vals (loop for (nil v) on initargs by #'cddr collect v))
                       (tmps (loop repeat n collect (gen-local "MI-V"))))
                  `((:declare-local ,class-tmp "LispObject")
                    ,@(compile-value-arg (second expr))
                    (:stloc ,class-tmp)
                    ,@(loop for v in vals for tmp in tmps
                            append `((:declare-local ,tmp "LispObject")
                                     ,@(compile-value-arg v)
                                     (:stloc ,tmp)))
                    (:ldloc ,class-tmp)
                    ,@(loop for (k nil) on initargs by #'cddr for tmp in tmps
                            append `(,@(compile-value-arg k) (:ldloc ,tmp)))
                    (:call ,(format nil "Runtime.MakeInstanceKV~D" n))))
                `((:declare-local ,class-tmp "LispObject")
                  ,@(compile-value-arg (second expr))
                  (:stloc ,class-tmp)
                  (:declare-local ,args-tmp "LispObject[]")
                  ,@(compile-args-array initargs)
                  (:stloc ,args-tmp)
                  (:ldloc ,class-tmp)
                  (:ldloc ,args-tmp)
                  (:call "Runtime.MakeInstanceWithInitargs"))))))

  (setf (gethash '%make-instance-dyn h)
        (lambda (expr)
          ;; Evaluate the class into a temp FIRST so the stack is empty while
          ;; compile-args-array pre-evaluates the initarg values. An initarg value
          ;; containing a tagbody (loop/dolist: which emit :LEAVE and labels that
          ;; require an empty CIL stack) was otherwise compiled with the class still
          ;; on the stack, producing an unbalanced (stack-underflow) method; invalid
          ;; CIL, e.g. cl-ppcre's (make-instance 'alternation :choices (loop ... collect
          ;; ...)). A plain call (list/mapcar) never hit this because it loads nothing
          ;; before its args.
          (let ((class-tmp (gen-local "MI-CLASS"))
                (args-tmp (gen-local "MI-ARGS")))
            `((:declare-local ,class-tmp "LispObject")
              ,@(compile-value-arg (second expr))
              (:stloc ,class-tmp)
              (:declare-local ,args-tmp "LispObject[]")
              ,@(compile-args-array (cddr expr))
              (:stloc ,args-tmp)
              (:ldloc ,class-tmp)
              (:ldloc ,args-tmp)
              (:call "Runtime.MakeInstanceDyn")))))

  ;; Derived predicates
  (setf (gethash 'zerop h)
        (lambda (expr)
          (if (= (length (cdr expr)) 1)
              `(,@(compile-value-arg (cadr expr)) (:call "Runtime.Zerop"))
              (compile-named-call 'zerop (cdr expr)))))
  (setf (gethash 'plusp h)
        (lambda (expr)
          (if (= (length (cdr expr)) 1)
              `(,@(compile-value-arg (cadr expr)) ,@(emit-fixnum 0) (:call "Runtime.GreaterThan"))
              (compile-named-call 'plusp (cdr expr)))))
  (setf (gethash 'minusp h)
        (lambda (expr)
          (if (= (length (cdr expr)) 1)
              `(,@(compile-value-arg (cadr expr)) ,@(emit-fixnum 0) (:call "Runtime.LessThan"))
              (compile-named-call 'minusp (cdr expr)))))
  (setf (gethash '%integer-evenp h) (lambda (expr) (compile-unary-call (cdr expr) "Runtime.IntegerEvenp")))
  ;; Destructuring &KEY: the lookup of a key and the check of the keyword argument list, as direct calls.
  (setf (gethash '%db-key-tail h) (lambda (expr) (compile-binary-call (cdr expr) "Runtime.DbKeyFind")))
  (setf (gethash '%db-key-ok h) (lambda (expr) (compile-ternary-call (cdr expr) "Runtime.DbKeyOk")))
  (setf (gethash '%db-key-check h)
        (lambda (expr)
          (flet ((simple-p (x) (or (symbolp x) (and (consp x) (eq (car x) 'quote)))))
            (if (and (= (length (cdr expr)) 3) (every #'simple-p (cdr expr)))
                (compile-expr `(if (%db-key-ok ,@(cdr expr)) nil (%db-key-slow ,@(cdr expr))))
                (compile-named-call '%db-key-check (cdr expr))))))
  (setf (gethash 'evenp h)
        (lambda (expr)
          (if (= (length (cdr expr)) 1)
              (let ((tmp (gensym "EVENP")))
                (compile-expr
                  ;; A fixnum-typed argument is tested on its low bit, unboxed.
                  (if (fixnum-typed-p (cadr expr))
                      `(= (logand ,(cadr expr) 1) 0)
                      `(let ((,tmp ,(cadr expr)))
                         (if (integerp ,tmp) (%integer-evenp ,tmp)
                             (error 'type-error :datum ,tmp :expected-type 'integer))))))
              (compile-named-call 'evenp (cdr expr)))))
  (setf (gethash 'oddp h)
        (lambda (expr)
          (if (= (length (cdr expr)) 1)
              (let ((tmp (gensym "ODDP")))
                (compile-expr
                  (if (fixnum-typed-p (cadr expr))
                      `(= (logand ,(cadr expr) 1) 1)
                      `(let ((,tmp ,(cadr expr)))
                         (if (integerp ,tmp) (not (%integer-evenp ,tmp))
                             (error 'type-error :datum ,tmp :expected-type 'integer))))))
              (compile-named-call 'oddp (cdr expr)))))

  ;; Math
  ;; A declared-float ABS computes the magnitude in place: the general entry
  ;; needs its argument boxed and hands back a fresh box, both of which the
  ;; declaration makes unnecessary.
  (setf (gethash (quote abs) h)
        (lambda (expr)
          (cond
            ((and (= (length (cdr expr)) 1) (double-float-typed-p (cadr expr)))
             `(,@(compile-as-double (cadr expr)) (:call "Math.AbsDouble")
               (:newobj "DoubleFloat")))
            ((and (= (length (cdr expr)) 1) (single-float-typed-p (cadr expr)))
             `(,@(compile-as-single (cadr expr)) (:conv-r4) (:call "Math.AbsSingle")
               (:newobj "SingleFloat")))
            (t (compile-unary-call (cdr expr) "Runtime.Abs")))))
  ;; SIGNUM of a fixnum is one of three cached fixnums; the raw lane keeps a
  ;; declared-fixnum local from being boxed just to reach the runtime entry.
  (setf (gethash 'signum h)
        (lambda (expr)
          (let ((args (cdr expr)))
            (if (and (= (length args) 1) (fixnum-typed-p (first args)))
                `(,@(compile-as-long expr) (:call "Fixnum.Make"))
                (compile-named-call 'signum args)))))
  ;; Fixnum-typed operands take the raw int64 path: (mod i 128) in a loop over an
  ;; Int64-slot counter otherwise boxes the counter on every iteration just to
  ;; call the generic entry.
  (dolist (op '(mod rem))
    (let ((op op)
          (generic (if (eq op 'mod) "Runtime.Mod" "Runtime.Rem")))
      (setf (gethash op h)
            (lambda (expr)
              (let ((args (cdr expr)))
                (cond ((and (= (length args) 2)
                            (fixnum-typed-p (first args))
                            (fixnum-typed-p (second args)))
                       (compile-fixmod args op))
                      ((and (= (length args) 2) (%mod-of-int-tree-p expr))
                       `(,@(compile-as-long expr) (:call "Fixnum.Make")))
                      ((and (eq op 'mod) (= (length args) 2) (try-compile-u64 expr)))
                      ((and (= (length args) 2) (try-compile-spec-mod-object expr)))
                      (t (compile-binary-call args generic))))))))
  (dolist (op-method '((floor . "Runtime.FloorOp") (truncate . "Runtime.TruncateOp")
                        (ceiling . "Runtime.CeilingOp") (round . "Runtime.RoundOp")))
    (let ((op (car op-method)) (method (cdr op-method)))
      (setf (gethash op h)
            (lambda (expr)
              (let ((args (cdr expr)))
                (cond ((and (not *in-mv-context*) (not *in-tail-position*)
                            (float-round-int-range expr))
                       `(,@(compile-as-long expr) (:call "Fixnum.Make")))
                      ((and (not *in-mv-context*) (not *in-tail-position*)
                            (consp (cdr args)) (null (cddr args))
                            (eq (%float-round-arg-kind op args) :double))
                       `(,@(compile-as-double (first args))
                         ,@(compile-as-double (second args))
                         (:call ,(ecase op
                                   (floor "Runtime.FloorQuotientD")
                                   (truncate "Runtime.TruncateQuotientD")
                                   (ceiling "Runtime.CeilingQuotientD")
                                   (round "Runtime.RoundQuotientD")))))
                      ((and (not *in-mv-context*) (not *in-tail-position*)
                            (null (cdr args))
                            (%float-round-arg-kind op args))
                       (let ((kind (%float-round-arg-kind op args)))
                         `(,@(compile-float-round-raw op (car args) kind)
                           (:call ,(if (eq kind :single)
                                       "Runtime.FloatIntegerS" "Runtime.FloatIntegerD")))))
                      ;; The tail of a body whose caller passed a value mode: the quotient (or both values) as
                      ;; the mode asks, with no MvReturn.
                      ((and *in-tail-position* (%mv-mode-local) (member (length args) '(1 2)))
                       `(,@(compile-value-args (if (= (length args) 1) (list (car args) 1) args))
                         ,@(%mv-mode-push)
                         (:call ,(concatenate 'string method "Mode"))))
                      ((= (length args) 1) (compile-binary-call (list (car args) 1) method))
                      ;; One value wanted of two fixnums: the quotient in int64,
                      ;; without building the second value.
                      ((and (= (length args) 2) (member op '(floor truncate ceiling round))
                            (not *in-mv-context*) (not *in-tail-position*)
                            (fixnum-exact-p (first args)) (fixnum-exact-p (second args)))
                       `(,@(compile-long-binop-spilled (first args) (second args))
                         (:call ,(ecase op (floor "Runtime.FloorFixnumBoxed") (truncate "Runtime.TruncateFixnumBoxed")
                                   (ceiling "Runtime.CeilingFixnumBoxed") (round "Runtime.RoundFixnumBoxed")))))
                      ((and (= (length args) 2) (not *in-mv-context*) (not *in-tail-position*)
                            (try-compile-spec-quotient-object expr)))
                      ((= (length args) 2) (compile-binary-call args method))
                      (t (compile-named-call op args))))))))
  (dolist (op '(ffloor ftruncate fceiling fround))
    (let ((op op))
      (setf (gethash op h)
            (lambda (expr)
              (let ((kind (and (not *in-mv-context*) (not *in-tail-position*)
                               (%float-round-arg-kind op (cdr expr)))))
                (case kind
                  (:single `(,@(compile-float-round-raw-args op (cdr expr) kind)
                             (:newobj "SingleFloat")))
                  (:double `(,@(compile-float-round-raw-args op (cdr expr) kind)
                             (:newobj "DoubleFloat")))
                  (t (compile-named-call op (cdr expr)))))))))
  (setf (gethash 'min h)
        (lambda (expr)
          (let ((args (cdr expr)))
            (cond ((%fixnum-min-max-p expr)
                   `(,@(compile-as-long expr) (:call "Fixnum.Make")))
                  ((%double-min-max-p expr)
                   `(,@(compile-as-double expr) (:newobj "DoubleFloat")))
                  ((= (length args) 0) (compile-named-call 'min args))
                  ((= (length args) 1) (compile-named-call 'min args))
                  ((= (length args) 2) (compile-binary-call args "Runtime.Min"))
                  (t (compile-expr (reduce (lambda (a b) `(min ,a ,b)) args)))))))
  (setf (gethash 'max h)
        (lambda (expr)
          (let ((args (cdr expr)))
            (cond ((%fixnum-min-max-p expr)
                   `(,@(compile-as-long expr) (:call "Fixnum.Make")))
                  ((%double-min-max-p expr)
                   `(,@(compile-as-double expr) (:newobj "DoubleFloat")))
                  ((= (length args) 0) (compile-named-call 'max args))
                  ((= (length args) 1) (compile-named-call 'max args))
                  ((= (length args) 2) (compile-binary-call args "Runtime.Max"))
                  (t (compile-expr (reduce (lambda (a b) `(max ,a ,b)) args)))))))
  ;; Real unary functions of a declared float: one raw System.Math call and one
  ;; box. The generic entry takes the argument boxed and returns a box, which a
  ;; raw parameter has to be boxed again for.
  (dolist (op '(sin cos tan exp atan sinh cosh tanh))
    (let ((op op)
          (entry (cdr (assoc op +double-real-unary-entries+))))
      (setf (gethash op h)
            (lambda (expr)
              (let ((args (cdr expr)))
                (cond
                  ((and (= (length args) 1) (not (compiling-at-safety-3-p))
                        (not (local-function-entry op))
                        (double-float-typed-p (first args)))
                   `(,@(compile-as-double (first args)) (:call ,entry)
                     (:newobj "DoubleFloat")))
                  ((and (= (length args) 1) (not (compiling-at-safety-3-p))
                        (not (local-function-entry op))
                        (single-float-typed-p (first args)))
                   `(,@(compile-as-single (first args)) (:conv-r8)
                     (:call ,entry) (:conv-r4) (:newobj "SingleFloat")))
                  (t (compile-named-call op args))))))))
  ;; SQRT and LOG of a declared float take the raw lane and box the result;
  ;; their value is complex for a negative argument, which the runtime entry
  ;; handles itself.
  (setf (gethash 'sqrt h)
        (lambda (expr)
          (let ((args (cdr expr)))
            (cond
              ((and (not (compiling-at-safety-3-p))
                    (= (length args) 1) (not (local-function-entry 'sqrt))
                    (double-float-typed-p (first args)))
               `(,@(compile-as-double (first args)) (:call "Runtime.SqrtDoubleBoxed")))
              ((and (not (compiling-at-safety-3-p))
                    (= (length args) 1) (not (local-function-entry 'sqrt))
                    (single-float-typed-p (first args)))
               `(,@(compile-as-single (first args)) (:call "Runtime.SqrtSingleBoxed")))
              (t (compile-named-call 'sqrt args))))))
  (setf (gethash 'log h)
        (lambda (expr)
          (let ((args (cdr expr)))
            (cond
              ((and (not (compiling-at-safety-3-p))
                    (= (length args) 1) (not (local-function-entry 'log))
                    (double-float-typed-p (first args)))
               `(,@(compile-as-double (first args)) (:call "Runtime.LogBoxedDouble")))
              ((and (not (compiling-at-safety-3-p))
                    (= (length args) 1) (not (local-function-entry 'log))
                    (single-float-typed-p (first args)))
               `(,@(compile-as-single (first args)) (:call "Runtime.LogBoxedSingle")))
              ((and (not (compiling-at-safety-3-p))
                    (= (length args) 2) (not (local-function-entry 'log))
                    (float-typed-p (first args)) (float-typed-p (second args)))
               (if (or (double-float-typed-p (first args))
                       (double-float-typed-p (second args)))
                   `(,@(compile-as-double-widened (first args))
                     ,@(compile-as-double-widened (second args))
                     (:call "Runtime.Log2BoxedDouble"))
                   `(,@(compile-as-single (first args))
                     ,@(compile-as-single (second args))
                     (:call "Runtime.Log2BoxedSingle"))))
              (t (compile-named-call 'log args))))))
  ;; ATAN with two arguments, in either float format.
  (setf (gethash 'atan h)
        (lambda (expr)
          (let ((args (cdr expr)))
            (cond
              ((and (not (compiling-at-safety-3-p))
                    (= (length args) 1) (not (local-function-entry 'atan))
                    (double-float-typed-p (first args)))
               `(,@(compile-as-double (first args)) (:call "Math.AtanDouble")
                 (:newobj "DoubleFloat")))
              ((and (not (compiling-at-safety-3-p))
                    (= (length args) 1) (not (local-function-entry 'atan))
                    (single-float-typed-p (first args)))
               `(,@(compile-as-single (first args)) (:conv-r8)
                 (:call "Math.AtanDouble") (:conv-r4) (:newobj "SingleFloat")))
              ((and (not (compiling-at-safety-3-p))
                    (= (length args) 2) (not (local-function-entry 'atan))
                    (float-typed-p (first args)) (float-typed-p (second args)))
               (if (or (double-float-typed-p (first args))
                       (double-float-typed-p (second args)))
                   `(,@(compile-as-double-widened (first args))
                     ,@(compile-as-double-widened (second args))
                     (:call "Runtime.Atan2DoubleBoxed"))
                   `(,@(compile-as-single (first args))
                     ,@(compile-as-single (second args))
                     (:call "Runtime.Atan2SingleBoxed"))))
              (t (compile-named-call 'atan args))))))
  ;; FLOAT with a prototype is a conversion to one format, not an array call.
  (setf (gethash 'float h)
        (lambda (expr)
          (let ((args (cdr expr)))
            (cond
              ((and (= (length args) 1) (not (compiling-at-safety-3-p))
                    (not (local-function-entry 'float)))
               (compile-unary-call args "Runtime.FloatDefault" "FLOAT"))
              ((and (= (length args) 2) (not (compiling-at-safety-3-p))
                    (not (local-function-entry 'float))
                    (typep (second args) '(or single-float double-float)))
               (let ((want-double (typep (second args) 'double-float))
                     (x (first args)))
                 (cond
                   ((and want-double (double-float-typed-p x))
                    `(,@(compile-as-double x) (:newobj "DoubleFloat")))
                   ((and (not want-double) (single-float-typed-p x))
                    `(,@(compile-as-single x) (:conv-r4) (:newobj "SingleFloat")))
                   (t
                    `(,@(compile-value-arg x)
                      (:call ,(if want-double "Runtime.FloatDouble"
                                  "Runtime.FloatSingle")))))))
              (t (compile-named-call 'float args))))))
  ;; SCALE-FLOAT of a declared float and a fixnum exponent: one scaleB.
  (setf (gethash 'scale-float h)
        (lambda (expr)
          (let ((args (cdr expr)))
            (if (and (= (length args) 2) (not (compiling-at-safety-3-p))
                     (not (local-function-entry 'scale-float)))
                (let ((x (first args)) (n (second args)))
                  (cond
                    ((and (not (compiling-at-safety-3-p)) (double-float-typed-p x) (fixnum-typed-p n))
                     `(,@(compile-as-double x) ,@(compile-expr-to-long n)
                       (:call "Runtime.ScaleFloatD")))
                    ((and (not (compiling-at-safety-3-p)) (single-float-typed-p x) (fixnum-typed-p n))
                     `(,@(compile-as-single x) ,@(compile-expr-to-long n)
                       (:call "Runtime.ScaleFloatS")))
                    (t (compile-binary-call args "Runtime.ScaleFloat"))))
                (compile-named-call 'scale-float args)))))
  (setf (gethash 'float-digits h)
        (lambda (expr)
          (let ((args (cdr expr)))
            (cond
              ((and (not (compiling-at-safety-3-p))
                    (= (length args) 1) (double-float-typed-p (first args)))
               `((:ldc-i8 53) (:call "Fixnum.Make")))
              ((and (not (compiling-at-safety-3-p))
                    (= (length args) 1) (single-float-typed-p (first args)))
               `((:ldc-i8 24) (:call "Fixnum.Make")))
              (t (compile-unary-call args "Runtime.FloatDigits" "FLOAT-DIGITS"))))))
  ;; COMPLEX of two numbers: one complex, no argument array.
  (setf (gethash 'complex h)
        (lambda (expr)
          (let ((args (cdr expr)))
            (if (and (member (length args) '(1 2))
                     (not (local-function-entry 'complex)))
                (if (= (length args) 1)
                    (compile-unary-call args "Runtime.MakeComplex1" "COMPLEX")
                    (compile-binary-call args "Runtime.MakeComplex2"))
                (compile-named-call 'complex args)))))
  ;; (POSITION-IF (LAMBDA (X) ...) SEQ) and its relatives, with a literal
  ;; one-parameter lambda and no keyword arguments: the lambda body is
  ;; substituted into a loop over the sequence instead of being made into a
  ;; function object. A lambda with a free variable is a closure, and building
  ;; one costs a LispFunction (about 240 B) on every call of the enclosing code.
  (dolist (op '(position-if position-if-not find-if find-if-not count-if count-if-not))
    (let ((op op))
      (setf (gethash op h)
            (lambda (expr)
              (let ((inline (inline-sequence-predicate-call op (cdr expr))))
                (if inline
                    (compile-expr inline)
                    (compile-named-call op (cdr expr))))))))
  (dolist (op '(gcd lcm))
    (let ((op op)
          (method (if (eq op 'gcd) "Runtime.Gcd" "Runtime.Lcm")))
      (setf (gethash op h)
            (lambda (expr)
              (let ((args (cdr expr)))
                (cond ((= (length args) 2) (compile-binary-call args method))
                      ;; Associative: three arguments fold into two native calls.
                      ((= (length args) 3)
                       (compile-expr `(,op (,op ,(first args) ,(second args))
                                           ,(third args))))
                      (t (compile-named-call op args))))))))
  (setf (gethash 'expt h)
        (lambda (expr)
          (if (= (length (cdr expr)) 2)
              (compile-binary-call (cdr expr) (%overflow-entry "Runtime.Expt"))
              (compile-named-call 'expt (cdr expr)))))
  (setf (gethash 'ash h)
        (lambda (expr)
          ;; (ASH x (THE FIXNUM 5)): the count is the literal 5 (macros that wrap every operand in THE).
          (let ((args (mapcar #'%strip-the-fixnum-literal (cdr expr))))
            (setf expr (cons (car expr) args))
            (if (= (length args) 2)
                (or (let ((split (%ash-sum-split args))) (and split (compile-expr split)))
                    (compile-ash-fast args)
                    (and (not (integerp (second args))) (fixnum-typed-p expr)
                         `(,@(compile-as-long expr) (:call "Fixnum.Make")))
                    (try-compile-u64 expr)
                    (compile-binary-call args "Runtime.Ash"))
                (compile-named-call 'ash args)))))
  ;; (ldb (byte SIZE POS) X) with literal SIZE and POS is a shift and a mask.
  ;; Open-code it instead of calling LDB, which conses the byte specifier and
  ;; calls BYTE-SIZE / BYTE-POSITION at run time. The rewritten form goes back
  ;; through COMPILE-EXPR, so LOGAND / ASH get their own fast paths.
  (setf (gethash '%ldb-field h)
        ;; (%LDB-FIELD X SIZE POS): the field of an integer for SIZE up to 62, read without building the
        ;; shifted and masked integers of the definition (Runtime.LdbField). X and POS are variables or
        ;; a literal POS, so the order they are read in does not matter.
        (lambda (expr)
          (let ((*in-tail-position* nil) (*in-mv-context* nil))
            `(,@(compile-value-arg (second expr))
              (:ldc-i4 ,(third expr))
              ,@(compile-value-arg (fourth expr))
              (:call "Runtime.LdbField")))))
  (setf (gethash '%ldb-sized h)
        ;; (%LDB-SIZED SIZE POS X): (LDB (BYTE SIZE POS) X) where SIZE or POS is not a literal; read in the order the
        ;; definition evaluates them, with no byte specifier made (Runtime.LdbSized).
        (lambda (expr)
          (let ((*in-tail-position* nil) (*in-mv-context* nil))
            `(,@(compile-value-arg (second expr))
              ,@(compile-value-arg (third expr))
              ,@(compile-value-arg (fourth expr))
              (:call "Runtime.LdbSized")))))
  (setf (gethash 'ldb h)
        (lambda (expr)
          (let ((spec (and (= (length (cdr expr)) 2) (%literal-byte-spec (cadr expr))))
                (field (%ldb-field-plan expr)))
            (if field (compile-expr field)
            (if (and (not spec) (%ldb-sized-plan expr)) (compile-expr (%ldb-sized-plan expr))
            (if (and spec (not (local-function-entry 'byte)))
                (let* ((size (car spec)) (pos (cdr spec))
                       (mask (1- (ash 1 size)))
                       (x (caddr expr))
                       ;; Masking X to the bits the field reads keeps the
                       ;; shifted intermediate a fixnum for a wide integer.
                       (lowmask (and (plusp pos) (< (+ size pos) 64)
                                     (1- (ash 1 (+ size pos))))))
                  (compile-expr
                   (cond ((zerop pos) `(logand ,x ,mask))
                         (lowmask `(logand (ash (logand ,x ,lowmask) ,(- pos)) ,mask))
                         (t `(logand (ash ,x ,(- pos)) ,mask)))))
                (if (= (length (cdr expr)) 2)
                    (compile-binary-call (cdr expr) "Runtime.Ldb")
                    (compile-named-call 'ldb (cdr expr)))))))))
  ;; A byte specifier is a cons (SIZE . POSITION), as BYTE builds it.
  (setf (gethash 'byte h)
        (lambda (expr)
          (cond
            ((/= (length (cdr expr)) 2)
             (compile-named-call 'byte (cdr expr)))
            ((and (typep (cadr expr) '(integer 0 *))
                  (typep (caddr expr) '(integer 0 *)))
             (compile-expr `(cons ,@(cdr expr))))
            (t
             ;; The checks come before the cons; a failed check calls the function,
             ;; which signals the type error.
             (let ((n (gensym "N")) (p (gensym "P")))
               (compile-expr
                `(let ((,n ,(cadr expr)) (,p ,(caddr expr)))
                   (if (and (integerp ,n) (>= ,n 0) (integerp ,p) (>= ,p 0))
                       (cons ,n ,p)
                       (funcall 'byte ,n ,p)))))))))
  (setf (gethash 'byte-size h)
        (lambda (expr)
          (if (= (length (cdr expr)) 1)
              (compile-expr `(car ,(cadr expr)))
              (compile-named-call 'byte-size (cdr expr)))))
  (setf (gethash 'byte-position h)
        (lambda (expr)
          (if (= (length (cdr expr)) 1)
              (compile-expr `(cdr ,(cadr expr)))
              (compile-named-call 'byte-position (cdr expr)))))
  ;; (dpb V (byte SIZE POS) X) with literal SIZE and POS, likewise. V is
  ;; evaluated before X in the rewritten form too, as the argument order says.
  (setf (gethash 'dpb h)
        (lambda (expr)
          (let ((spec (and (= (length (cdr expr)) 3) (%literal-byte-spec (caddr expr)))))
            (if (and spec (not (local-function-entry 'byte)))
                (let* ((size (car spec)) (pos (cdr spec))
                       (mask (1- (ash 1 size)))
                       (v (cadr expr)) (x (cadddr expr)))
                  (compile-expr
                   `(logior ,(if (zerop pos)
                                 `(logand ,v ,mask)
                                 `(ash (logand ,v ,mask) ,pos))
                            (logand ,x ,(lognot (ash mask pos))))))
                (if (= (length (cdr expr)) 3)
                    (compile-ternary-call (cdr expr) "Runtime.Dpb")
                    (compile-named-call 'dpb (cdr expr)))))))
  (dolist (op '(mask-field deposit-field))
    (let ((op op))
      (setf (gethash op h)
            (lambda (expr)
              (cond ((%literal-byte-field-form-p expr)
                     (compile-expr (%literal-byte-field-as-logand expr)))
                    ((and (eq op 'mask-field) (try-compile-mfield expr)))
                    (t (compile-named-call op (cdr expr))))))))
  (dolist (op '(logandc1 logandc2 logorc1 logorc2 lognand lognor logeqv))
    (let ((op op))
      (setf (gethash op h)
            (lambda (expr)
              (let ((form (%logical-complement-form expr)))
                (if form
                    (compile-expr form)
                    (compile-named-call op (cdr expr))))))))
  (setf (gethash 'lognot h)
        (lambda (expr)
          (let ((args (cdr expr)))
            (cond
              ((and (= (length args) 1) (fixnum-typed-p (first args)))
               (compile-fixbit-not args))
              ((= (length args) 1)
               (compile-unary-call args "Runtime.Lognot"))
              (t (compile-named-call 'lognot args))))))
  (setf (gethash 'logcount h)
        (lambda (expr)
          (if (= (length (cdr expr)) 1)
              (compile-unary-call (cdr expr) "Runtime.Logcount")
              (compile-named-call 'logcount (cdr expr)))))
  (setf (gethash 'logtest h)
        (lambda (expr)
          (if (= (length (cdr expr)) 2)
              (if (%logbit-rewrite expr)
                  (compile-form (%logbit-rewrite expr))
                  (compile-binary-call (cdr expr) "Runtime.Logtest"))
              (compile-named-call 'logtest (cdr expr)))))
  (setf (gethash 'integer-length h)
        (lambda (expr)
          (if (= (length (cdr expr)) 1)
              (compile-unary-call (cdr expr) "Runtime.IntegerLength")
              (compile-named-call 'integer-length (cdr expr)))))
  (setf (gethash 'logbitp h)
        (lambda (expr)
          (if (= (length (cdr expr)) 2)
              (if (%logbit-rewrite expr)
                  (compile-form (%logbit-rewrite expr))
                  (compile-binary-call (cdr expr) "Runtime.Logbitp"))
              (compile-named-call 'logbitp (cdr expr)))))
  (dolist (item (list (list 'logior "Runtime.Logior2" "Runtime.Logior" 0 :or)
                      (list 'logand "Runtime.Logand2" "Runtime.Logand" -1 :and)
                      (list 'logxor "Runtime.Logxor2" "Runtime.Logxor" 0 :xor)))
    (let ((op (first item)) (method2 (second item)) (methodN (third item))
          (zero-val (fourth item)) (cil-op (fifth item)))
      (setf (gethash op h)
            (lambda (expr)
              (let ((args (cdr expr)))
                (case (length args)
                  (0 (emit-fixnum zero-val))
                  (1 `(,@(let ((*in-tail-position* nil) (*in-mv-context* nil)) (compile-expr (first args)))
                       (:call "Runtime.CheckInteger1")))
                  ;; Asked of the whole form, not the operands: (logand X M)
                  ;; with a non-negative M is exact even when X is not.
                  (2 (cond ((%rotate-byte-32-long-p expr)
                            `(,@(compile-as-long expr) (:call "Fixnum.Make")))
                           ((fixnum-typed-p expr)
                            (compile-fixbit-binop args cil-op))
                           ((let ((c (try-compile-spec-ash-mask expr)))
                              (and c (append c (list (list :call "Fixnum.Make"))))))
                           ((try-compile-u64 expr))
                           (t (compile-binary-call args method2))))
                  (t (if (or (<= (length args) 8) (%nary-fixnum-foldable-p op args))
                         (compile-expr (list* op (list op (first args) (second args)) (cddr args)))
                         `(,@(compile-args-array args) (:call ,methodN))))))))))

  ;; I/O
  (setf (gethash 'print h)
        (lambda (expr)
          (let ((nargs (length (cdr expr))))
            (cond ((= nargs 1) `(,@(compile-value-arg (cadr expr)) (:call "Runtime.Print")))
                  ((= nargs 2) `(,@(compile-value-args (list (cadr expr) (caddr expr))) (:call "Runtime.Print2")))
                  (t (compile-static-program-error (format nil "PRINT: wrong number of arguments: ~a (expected 1-2)" nargs)))))))
  (setf (gethash 'prin1 h)
        (lambda (expr)
          (let ((nargs (length (cdr expr))))
            (cond ((= nargs 1) `(,@(compile-value-arg (cadr expr)) (:call "Runtime.Prin1")))
                  ((= nargs 2) `(,@(compile-value-args (list (cadr expr) (caddr expr))) (:call "Runtime.Prin12")))
                  (t (compile-static-program-error (format nil "PRIN1: wrong number of arguments: ~a (expected 1-2)" nargs)))))))
  (setf (gethash 'princ h)
        (lambda (expr)
          (let ((nargs (length (cdr expr))))
            (cond ((= nargs 1) `(,@(compile-value-arg (cadr expr)) (:call "Runtime.Princ")))
                  ((= nargs 2) `(,@(compile-value-args (list (cadr expr) (caddr expr))) (:call "Runtime.Princ2")))
                  (t (compile-static-program-error (format nil "PRINC: wrong number of arguments: ~a (expected 1-2)" nargs)))))))
  (setf (gethash 'terpri h)
        (lambda (expr)
          (if (> (length (cdr expr)) 1)
              (compile-static-program-error (format nil "TERPRI: wrong number of arguments: ~a (expected 0-1)" (length (cdr expr))))
              (if (null (cdr expr))
                  '((:call "Runtime.Terpri0"))
                  (compile-unary-call (cdr expr) "Runtime.Terpri1")))))
  (setf (gethash 'fresh-line h)
        (lambda (expr)
          (if (> (length (cdr expr)) 1)
              (compile-static-program-error (format nil "FRESH-LINE: wrong number of arguments: ~a (expected 0-1)" (length (cdr expr))))
              (if (null (cdr expr))
                  '((:call "Runtime.FreshLine0"))
                  (compile-unary-call (cdr expr) "Runtime.FreshLine1")))))
  (dolist (spec '((finish-output "FINISH-OUTPUT" "Runtime.FinishOutput0" "Runtime.FinishOutput1")
                  (force-output "FORCE-OUTPUT" "Runtime.ForceOutput0" "Runtime.ForceOutput1")))
    (let ((name (first spec)) (label (second spec)) (call0 (third spec)) (call1 (fourth spec)))
      (setf (gethash name h)
            (lambda (expr)
              (cond ((> (length (cdr expr)) 1)
                     (compile-named-call name (cdr expr)))
                    ((null (cdr expr)) `((:call ,call0)))
                    (t (compile-unary-call (cdr expr) call1)))))))
  (dolist (spec '((%format-nil-0 "Runtime.FormatNil0" 0)
                  (%format-nil-1 "Runtime.FormatNil1" 1)
                  (%format-nil-2 "Runtime.FormatNil2" 2)
                  (%format-nil-3 "Runtime.FormatNil3" 3)
                  (%format-nil-4 "Runtime.FormatNil4" 4)))
    (let ((name (first spec)) (method (second spec)) (n (third spec)))
      (setf (gethash name h)
            (lambda (expr)
              (let ((args (cdr expr)))
                (unless (= (length args) (1+ n))
                  (compile-static-program-error "internal FORMAT inline path: wrong argument count"))
                `(,@(compile-value-args args)
                  (:call ,method)))))))
  ;; One- and two-argument calls of the commonest string functions: the entry is called directly, with no
  ;; function lookup, mode handling or values reset (they answer one value). Not when the call is declared NOTINLINE.
  (dolist (spec '((string= 2 "Runtime.StringEq2") (string-equal 2 "Runtime.StringEqual2")
                  (string-upcase 1 "Runtime.StringUpcase1") (string-downcase 1 "Runtime.StringDowncase1")
                  (princ-to-string 1 "Runtime.PrincToString") (sxhash 1 "Runtime.Sxhash")))
    (let ((name (first spec)) (nargs (second spec)) (method (third spec)))
      (setf (gethash name h)
            (lambda (expr)
              (let ((args (cdr expr)))
                (if (and (= (length args) nargs)
                         (not (member name *notinline-functions*))
                         (not (%global-notinline-p name)))
                    (if (= nargs 1)
                        (compile-unary-call args method)
                        (compile-binary-call args method))
                    (compile-named-call name args)))))))
  (setf (gethash 'write-to-string h)
        (lambda (expr)
          (let ((args (cdr expr)))
            (if (and (= (length args) 3) (eq (second args) :base)
                     (not (member 'write-to-string *notinline-functions*))
                     (not (%global-notinline-p 'write-to-string)))
                (let ((ts (gen-local "WTS")) (tv (gen-local "WTB")))
                  `((:declare-local ,ts "LispObject")
                    (:declare-local ,tv "LispObject")
                    ,@(let ((*in-tail-position* nil) (*in-mv-context* nil))
                        (compile-expr (first args))) (:stloc ,ts)
                    ,@(let ((*in-tail-position* nil) (*in-mv-context* nil))
                        (compile-expr (third args))) (:stloc ,tv)
                    (:ldloc ,ts)
                    (:ldloc ,tv)
                    (:call "Runtime.WriteToStringBase")))
                (compile-named-call 'write-to-string args)))))
  (setf (gethash 'format h)
        (lambda (expr)
          ;; A literal control string of simple directives is written as the stream calls it
          ;; means (%FORMAT-SIMPLE-FORM).
          (let ((simple (and (not *cross-compiling*)
                             (not (local-function-entry 'format))
                             (not (macrolet-shadowed-p 'format))
                             (not (member 'format *notinline-functions*))
                             (not (%global-notinline-p 'format))
                             (%format-simple-form (cdr expr)))))
            (if simple
                (compile-expr simple)
                (let ((stream-tmp (gen-local "FMTDST")) (args-tmp (gen-local "FMTARGS")))
                  `((:declare-local ,stream-tmp "LispObject")
                    (:declare-local ,args-tmp "LispObject[]")
                    ,@(compile-value-arg (cadr expr)) (:stloc ,stream-tmp)
                    ,@(compile-args-array (cddr expr)) (:stloc ,args-tmp)
                    (:ldloc ,stream-tmp) (:ldloc ,args-tmp)
                    (:call "Runtime.Format")))))))
  (setf (gethash 'open h)
        (lambda (expr)
          (if (null (cdr expr))
              (compile-static-program-error "OPEN: wrong number of arguments: 0 (expected at least 1)")
              (let ((path-tmp (gen-local "OPNDST")) (args-tmp (gen-local "OPNARGS")))
                `((:declare-local ,path-tmp "LispObject")
                  (:declare-local ,args-tmp "LispObject[]")
                  ,@(compile-value-arg (cadr expr)) (:stloc ,path-tmp)
                  ,@(compile-args-array (cddr expr)) (:stloc ,args-tmp)
                  (:ldloc ,path-tmp) (:ldloc ,args-tmp)
                  (:call "Runtime.OpenFile"))))))
  ;; open-stream-p goes through the named call (symbol-function), not a direct
  ;; Runtime.OpenStreamP inline, so a user-defined method: e.g. flexi-streams,
  ;; whose open-stream-p delegates to the underlying stream: is dispatched
  ;; instead of the builtin gray-stream default (which always returns T). When no
  ;; user method exists the symbol-function is still the builtin, so the default
  ;; behavior is unchanged.
  (setf (gethash 'open-stream-p h) (lambda (expr) (compile-named-call 'open-stream-p (cdr expr))))
  (setf (gethash 'read-line h)
        (lambda (expr)
          (let ((nargs (length (cdr expr))))
            (cond
              ((= nargs 4) (compile-named-call 'read-line (cdr expr)))
              ((= nargs 0) (%tail-mode-call `(,@(compile-value-args (list '*standard-input* t nil)) (:call "Runtime.ReadLineMv"))))
              ((= nargs 1) (%tail-mode-call `(,@(compile-value-args (list (cadr expr) t nil)) (:call "Runtime.ReadLineMv"))))
              ((= nargs 2) (%tail-mode-call `(,@(compile-value-args (list (cadr expr) (caddr expr) nil)) (:call "Runtime.ReadLineMv"))))
              ((= nargs 3) (%tail-mode-call `(,@(compile-value-args (list (cadr expr) (caddr expr) (cadddr expr))) (:call "Runtime.ReadLineMv"))))
              (t (compile-static-program-error (format nil "READ-LINE: wrong number of arguments: ~a (expected 0-4)" nargs)))))))
  (setf (gethash 'read-char h)
        (lambda (expr)
          (let ((nargs (length (cdr expr))))
            (cond
              ((= nargs 4) (compile-named-call 'read-char (cdr expr)))
              ((= nargs 0) `(,@(compile-value-args (list '*standard-input* t nil)) (:call "Runtime.ReadChar")))
              ((= nargs 1) `(,@(compile-value-args (list (cadr expr) t nil)) (:call "Runtime.ReadChar")))
              ((= nargs 2) `(,@(compile-value-args (list (cadr expr) (caddr expr) nil)) (:call "Runtime.ReadChar")))
              ((= nargs 3) `(,@(compile-value-args (list (cadr expr) (caddr expr) (cadddr expr))) (:call "Runtime.ReadChar")))
              (t (compile-static-program-error (format nil "READ-CHAR: wrong number of arguments: ~a (expected 0-4)" nargs)))))))
  ;; (read-byte stream [eof-error-p [eof-value]]): the three-argument entry, with no
  ;; argument array (the generic call allocated one per byte).
  (setf (gethash 'read-byte h)
        (lambda (expr)
          (let ((nargs (length (cdr expr))))
            (cond
              ((= nargs 1) `(,@(compile-value-args (list (cadr expr) t nil)) (:call "Runtime.ReadByteDirect")))
              ((= nargs 2) `(,@(compile-value-args (list (cadr expr) (caddr expr) nil)) (:call "Runtime.ReadByteDirect")))
              ((= nargs 3) `(,@(compile-value-args (list (cadr expr) (caddr expr) (cadddr expr))) (:call "Runtime.ReadByteDirect")))
              (t (compile-named-call 'read-byte (cdr expr)))))))
  (setf (gethash 'read-char-no-hang h)
        (lambda (expr)
          (let ((nargs (length (cdr expr))))
            (cond
              ((= nargs 4) (compile-named-call 'read-char-no-hang (cdr expr)))
              ((= nargs 0) `(,@(compile-value-args (list '*standard-input* t nil)) (:call "Runtime.ReadCharNoHang")))
              ((= nargs 1) `(,@(compile-value-args (list (cadr expr) t nil)) (:call "Runtime.ReadCharNoHang")))
              ((= nargs 2) `(,@(compile-value-args (list (cadr expr) (caddr expr) nil)) (:call "Runtime.ReadCharNoHang")))
              ((= nargs 3) `(,@(compile-value-args (list (cadr expr) (caddr expr) (cadddr expr))) (:call "Runtime.ReadCharNoHang")))
              (t (compile-static-program-error (format nil "READ-CHAR-NO-HANG: wrong number of arguments: ~a (expected 0-4)" nargs)))))))
  (setf (gethash 'listen h)
        (lambda (expr)
          (if (null (cdr expr))
              `(,@(compile-value-arg '*standard-input*) (:call "Runtime.Listen"))
              (compile-unary-call (cdr expr) "Runtime.Listen"))))
  (setf (gethash 'clear-input h)
        (lambda (expr)
          (if (null (cdr expr))
              `(,@(compile-value-arg '*standard-input*) (:call "Runtime.ClearInput"))
              (compile-unary-call (cdr expr) "Runtime.ClearInput"))))
  (setf (gethash 'write-byte h) (lambda (expr) (compile-binary-call (cdr expr) "Runtime.WriteByte")))
  (setf (gethash 'peek-char h)
        (lambda (expr)
          (let ((nargs (length (cdr expr))))
            (cond
              ((= nargs 5) (compile-named-call 'peek-char (cdr expr)))
              ((= nargs 0) `(,@(compile-value-args (list nil '*standard-input* t nil)) (:call "Runtime.PeekChar")))
              ((= nargs 1) `(,@(compile-value-args (list (cadr expr) '*standard-input* t nil)) (:call "Runtime.PeekChar")))
              ((= nargs 2) `(,@(compile-value-args (list (cadr expr) (caddr expr) t nil)) (:call "Runtime.PeekChar")))
              ((= nargs 3) `(,@(compile-value-args (list (cadr expr) (caddr expr) (cadddr expr) nil)) (:call "Runtime.PeekChar")))
              ((= nargs 4) `(,@(compile-value-args (list (cadr expr) (caddr expr) (cadddr expr) (car (cddddr expr)))) (:call "Runtime.PeekChar")))
              (t (compile-static-program-error (format nil "PEEK-CHAR: wrong number of arguments: ~a (expected 0-5)" nargs)))))))
  (setf (gethash 'unread-char h)
        (lambda (expr)
          (if (= (length (cdr expr)) 1)
              `(,@(compile-value-arg (cadr expr)) ,@(compile-value-arg '*standard-input*) (:call "Runtime.UnreadChar"))
              (compile-binary-call (cdr expr) "Runtime.UnreadChar"))))
  (setf (gethash 'write h)
        (lambda (expr)
          (let ((args (cdr expr)))
            (cond
              ((and (= (length args) 3) (eq (second args) :stream))
               `(,@(compile-value-args (list (first args) (third args)))
                 (:call "Runtime.WriteStream2")))
              ((and (= (length args) 5) (eq (second args) :stream)
                    (member (fourth args) '(:escape :base :radix)))
               (let ((method (ecase (fourth args)
                               (:escape "Runtime.WriteStreamEscape3")
                               (:base "Runtime.WriteStreamBase3")
                               (:radix "Runtime.WriteStreamRadix3"))))
                 `(,@(compile-value-args (list (first args) (third args) (fifth args)))
                   (:call ,method))))
              (t (compile-named-call 'write args))))))
  (setf (gethash 'write-char h)
        (lambda (expr)
          (if (= (length (cdr expr)) 1)
              `(,@(compile-value-arg (cadr expr)) ,@(compile-value-arg '*standard-output*) (:call "Runtime.WriteChar"))
              (compile-binary-call (cdr expr) "Runtime.WriteChar"))))
  ;; No :start/:end: call the two/one-argument entry points directly. The
  ;; args-array form allocates a LispObject[] per call, which output-heavy code
  ;; pays on every string it writes.
  (setf (gethash 'write-string h)
        (lambda (expr)
          (let ((args (cdr expr)))
            (case (length args)
              (1 (compile-unary-call args "Runtime.WriteString1"))
              (2 (compile-binary-call args "Runtime.WriteString2"))
              (6 (if (and (eq (third args) :start) (eq (fifth args) :end))
                     `(,@(compile-value-args (list (first args) (second args)
                                                   (fourth args) (sixth args)))
                       (:call "Runtime.WriteString4"))
                     `(,@(compile-args-array args) (:call "Runtime.WriteString"))))
              (t `(,@(compile-args-array args) (:call "Runtime.WriteString")))))))
  (setf (gethash 'write-line h)
        (lambda (expr)
          (let ((args (cdr expr)))
            (case (length args)
              (1 (compile-unary-call args "Runtime.WriteLine1"))
              (2 (compile-binary-call args "Runtime.WriteLine2"))
              (6 (if (and (eq (third args) :start) (eq (fifth args) :end))
                     `(,@(compile-value-args (list (first args) (second args)
                                                   (fourth args) (sixth args)))
                       (:call "Runtime.WriteLine4"))
                     `(,@(compile-args-array args) (:call "Runtime.WriteLine"))))
              (t `(,@(compile-args-array args) (:call "Runtime.WriteLine")))))))
  (setf (gethash 'directory h) (lambda (expr) `(,@(compile-args-array (cdr expr)) (:call "Runtime.Directory"))))
  (setf (gethash 'probe-file h) (lambda (expr) (compile-unary-call (cdr expr) "Runtime.ProbeFile")))
  (setf (gethash 'truename h) (lambda (expr) (compile-unary-call (cdr expr) "Runtime.Truename")))
  (setf (gethash 'delete-file h) (lambda (expr) (compile-unary-call (cdr expr) "Runtime.DeleteFile")))
  (setf (gethash 'file-author h) (lambda (expr) (compile-unary-call (cdr expr) "Runtime.FileAuthor")))
  (setf (gethash 'file-error-pathname h) (lambda (expr) (compile-unary-call (cdr expr) "Runtime.FileErrorPathname")))
  (setf (gethash 'rename-file h) (lambda (expr) (compile-binary-call (cdr expr) "Runtime.RenameFile")))
  (setf (gethash 'file-write-date h) (lambda (expr) (compile-unary-call (cdr expr) "Runtime.FileWriteDate")))

  ;; String streams / pathnames
  (setf (gethash 'make-string-output-stream h)
        (lambda (expr)
          (if (null (cdr expr))
              '((:call "Runtime.MakeStringOutputStream"))
              (compile-named-call 'make-string-output-stream (cdr expr)))))
  ;; (close stream) with no keyword: the one-argument entry, no argument array and no keyword scan.
  (setf (gethash 'close h)
        (lambda (expr)
          (if (= (length (cdr expr)) 1)
              (compile-unary-call (cdr expr) "Runtime.CloseStream1")
              (compile-named-call 'close (cdr expr)))))
  (setf (gethash 'get-output-stream-string h) (lambda (expr) (compile-unary-call (cdr expr) "Runtime.GetOutputStreamString")))
  (setf (gethash 'make-string-input-stream h) (lambda (expr) `(,@(compile-args-array (cdr expr)) (:call "Runtime.MakeStringInputStream"))))
  (setf (gethash 'make-pathname h) (lambda (expr) `(,@(compile-args-array (cdr expr)) (:call "Runtime.MakePathname"))))
  (setf (gethash 'pathname h) (lambda (expr) (compile-unary-call (cdr expr) "Runtime.Pathname")))
  (setf (gethash 'namestring h) (lambda (expr) (compile-unary-call (cdr expr) "Runtime.Namestring")))

  ;; Read
  (setf (gethash 'read h)
        (lambda (expr)
          (let ((nargs (length (cdr expr))))
            (cond
              ((> nargs 4) (compile-static-program-error (format nil "READ: too many arguments: ~D (expected at most 4)" nargs)))
              ;; With recursive-p: fall through to generic dispatch (registered LispFunction handles it)
              ((= nargs 4) (compile-named-call 'read (cdr expr)))
              ((= nargs 0) `(,@(compile-value-args (list '*standard-input* t nil)) (:call "Runtime.ReadFromStream")))
              ((= nargs 1) `(,@(compile-value-args (list (cadr expr) t nil)) (:call "Runtime.ReadFromStream")))
              ((= nargs 3) `(,@(compile-value-args (list (cadr expr) (caddr expr) (cadddr expr))) (:call "Runtime.ReadFromStream")))
              (t `(,@(compile-value-args (list (cadr expr) (caddr expr) nil)) (:call "Runtime.ReadFromStream")))))))
  ;; (read-from-string s) with one argument: a direct call, no argument array.
  (setf (gethash 'read-from-string h)
        (lambda (expr)
          (if (= (length (cdr expr)) 1)
              (%tail-mode-call (compile-unary-call (cdr expr) "Runtime.ReadFromString1"))
              `(,@(compile-args-array (cdr expr)) (:call "Runtime.ReadFromString")))))
  (setf (gethash 'read-preserving-whitespace h)
        (lambda (expr)
          (let ((nargs (length (cdr expr))))
            (cond
              ((> nargs 4) (compile-static-program-error (format nil "READ-PRESERVING-WHITESPACE: too many arguments: ~D (expected at most 4)" nargs)))
              ;; With recursive-p: fall through to generic dispatch
              ((= nargs 4) (compile-named-call 'read-preserving-whitespace (cdr expr)))
              ((= nargs 0) `(,@(compile-value-args (list '*standard-input* t nil)) (:call "Runtime.ReadPreservingWhitespace")))
              ((= nargs 1) `(,@(compile-value-args (list (cadr expr) t nil)) (:call "Runtime.ReadPreservingWhitespace")))
              ((= nargs 3) `(,@(compile-value-args (list (cadr expr) (caddr expr) (cadddr expr))) (:call "Runtime.ReadPreservingWhitespace")))
              (t `(,@(compile-value-args (list (cadr expr) (caddr expr) nil)) (:call "Runtime.ReadPreservingWhitespace")))))))

  ;; Eval / gensym / misc
  (setf (gethash 'eval h) (lambda (expr) (compile-unary-call (cdr expr) "Runtime.Eval")))
  (setf (gethash 'gensym h)
        (lambda (expr)
          (if (cdr expr)
              (compile-unary-call (cdr expr) "Runtime.Gensym")
              '((:call "Runtime.Gensym0")))))
  (setf (gethash 'streamp h)
        (lambda (expr)
          (if (and (cdr expr) (null (cddr expr)))
              `(,@(compile-value-arg (cadr expr)) ,@(compile-quoted 'stream) (:call "Runtime.Typep"))
              (compile-named-call 'streamp (cdr expr)))))
  (setf (gethash 'lisp-implementation-type h)
        (lambda (expr)
          (if (null (cdr expr))
              '((:ldstr "dotcl") (:newobj "LispString"))
              (compile-named-call 'lisp-implementation-type (cdr expr)))))

  ;; String / char ops
  (setf (gethash 'random h)
        (lambda (expr)
          (let ((n (length (cdr expr))))
            (cond
              ((= n 1) (compile-unary-call (cdr expr) "Runtime.Random" "RANDOM"))
              ((= n 2) (compile-binary-call (cdr expr) "Runtime.Random2" "RANDOM"))
              (t (compile-static-program-error (format nil "RANDOM: wrong number of arguments: ~a (expected 1 or 2)" n)))))))
  (setf (gethash 'string-trim h) (lambda (expr) (compile-binary-call (cdr expr) "Runtime.StringTrim")))
  (setf (gethash 'string-left-trim h) (lambda (expr) (compile-binary-call (cdr expr) "Runtime.StringLeftTrim")))
  (setf (gethash 'string-right-trim h) (lambda (expr) (compile-binary-call (cdr expr) "Runtime.StringRightTrim")))
  (setf (gethash 'char-code h) (lambda (expr) (compile-unary-call (cdr expr) "Runtime.CharCode")))
  ;; One-argument character functions: a direct call, not a call through the function cell.
  (dolist (spec '((alpha-char-p "Runtime.AlphaCharP") (alphanumericp "Runtime.Alphanumericp")
                  (upper-case-p "Runtime.UpperCaseP") (lower-case-p "Runtime.LowerCaseP")
                  (both-case-p "Runtime.BothCaseP") (graphic-char-p "Runtime.GraphicCharP")
                  (char-upcase "Runtime.CharUpcase") (char-downcase "Runtime.CharDowncase")))
    (let ((method (second spec)))
      (setf (gethash (first spec) h)
            (lambda (expr) (compile-unary-call (cdr expr) method)))))
  (setf (gethash 'code-char h)
        (lambda (expr)
          (if (and (= (length (cdr expr)) 1) (fixnum-typed-p (second expr)))
              `(,@(compile-expr-to-long (second expr)) (:call "Runtime.CodeCharL"))
              (compile-unary-call (cdr expr) "Runtime.CodeChar"))))
  (setf (gethash 'digit-char-p h)
        (lambda (expr)
          (let ((args (cdr expr)) (nargs (length (cdr expr))))
            (cond
              ((= nargs 0) (compile-static-program-error "DIGIT-CHAR-P: too few arguments: 0 (expected 1-2)"))
              ((> nargs 2) (compile-static-program-error (format nil "DIGIT-CHAR-P: too many arguments: ~D (expected 1-2)" nargs)))
              ;; The default radix has to be pushed as an i8: Fixnum.Make takes a
              ;; long, and an i4 there is an unverifiable stack-type mismatch.
              ((= nargs 1) `(,@(compile-value-arg (car args)) ,@(emit-fixnum 10) (:call "Runtime.DigitCharP")))
              (t (compile-binary-call args "Runtime.DigitCharP"))))))
  (setf (gethash 'string h) (lambda (expr) (compile-unary-call (cdr expr) "Runtime.String")))
  ;; CHAR / SCHAR in value position. SCHAR had no entry at all, so every bare
  ;; element read went through the generic call; CHAR had one that still boxed
  ;; the subscript. Both are the same two-argument element read, and the typed
  ;; entry takes the subscript raw.
  (setf (gethash 'char h)
        (lambda (expr)
          (if (= (length (cdr expr)) 2)
              (compile-string-char-as-object (cadr expr) (caddr expr))
              (compile-named-call 'char (cdr expr)))))
  (setf (gethash 'schar h)
        (lambda (expr)
          (if (= (length (cdr expr)) 2)
              (compile-string-char-as-object (cadr expr) (caddr expr))
              (compile-named-call 'schar (cdr expr)))))
  (setf (gethash 'search h)
        (lambda (expr)
          (let ((n-args (length (cdr expr))))
            (cond
              ((< n-args 2) (compile-static-program-error (format nil "SEARCH: wrong number of arguments: ~a (expected at least 2)" n-args)))
              ((cddr (cdr expr)) (compile-named-call 'search (cdr expr)))
              (t (compile-binary-call (cdr expr) "Runtime.Search" "SEARCH"))))))

  ;; Symbol ops
  (setf (gethash 'symbol-name h) (lambda (expr) (compile-unary-call (cdr expr) "Runtime.SymbolName")))
  (setf (gethash 'symbol-package h) (lambda (expr) (compile-unary-call (cdr expr) "Runtime.SymbolPackage")))

  ;; Package ops (eq-accessible versions; string= versions remain in compile-form fallback)
  (setf (gethash 'hash-table-pairs h) (lambda (expr) (compile-unary-call (cdr expr) "Runtime.HashTablePairs")))
  (setf (gethash 'hash-table-flat h) (lambda (expr) (compile-unary-call (cdr expr) "Runtime.HashTableFlat")))
  (setf (gethash 'find-package h) (lambda (expr) (compile-unary-call (cdr expr) "Runtime.FindPackage")))
  (setf (gethash 'package-name h) (lambda (expr) (compile-unary-call (cdr expr) "Runtime.PackageName")))
  (setf (gethash 'package-error-package h) (lambda (expr) (compile-unary-call (cdr expr) "Runtime.PackageErrorPackage")))
  (setf (gethash 'delete-package h) (lambda (expr) (compile-unary-call (cdr expr) "Runtime.DeletePackage")))
  (setf (gethash 'find-symbol h)
        (lambda (expr)
          (case (length (cdr expr))
            (1 (%tail-mode-call `(,@(compile-value-arg (cadr expr))
                                (:call "Runtime.FindSymbol1"))))
            (2 (%tail-mode-call `(,@(compile-value-args (cdr expr))
                                (:call "Runtime.FindSymbol2"))))
            (t `(,@(compile-args-array (cdr expr))
                 (:call "Runtime.FindSymbolMv"))))))
  (setf (gethash 'unintern h) (lambda (expr) `(,@(compile-args-array (cdr expr)) (:call "Runtime.UninternSymbol"))))
  (setf (gethash 'package-used-by-list h) (lambda (expr) (compile-unary-call (cdr expr) "Runtime.PackageUsedByList")))
  (setf (gethash 'package-use-list h) (lambda (expr) (compile-unary-call (cdr expr) "Runtime.PackageUseListL")))
  (setf (gethash 'package-shadowing-symbols h) (lambda (expr) (compile-unary-call (cdr expr) "Runtime.PackageShadowingSymbols")))
  (setf (gethash 'package-nicknames h) (lambda (expr) (compile-unary-call (cdr expr) "Runtime.PackageNicknamesList")))
  (setf (gethash 'list-all-packages h) (lambda (expr) `(,@(compile-args-array (cdr expr)) (:call "Runtime.ListAllPackagesV"))))
  (setf (gethash 'make-package h) (lambda (expr) `(,@(compile-args-array (cdr expr)) (:call "Runtime.MakePackageK"))))
  (setf (gethash 'rename-package h) (lambda (expr) `(,@(compile-args-array (cdr expr)) (:call "Runtime.RenamePackage"))))

  ;; Sequence ops
  (setf (gethash 'elt h)
        (lambda (expr)
          (let ((a (%elt-as-aref expr)))
            (cond (a (compile-aref-form a))
                  ;; A subscript known to be a fixnum goes in raw, as for SCHAR (no Fixnum made for it).
                  ((and (= (length (cdr expr)) 2) (fixnum-typed-p (third expr))
                        (not (local-function-entry (quote elt))))
                   (%elt-long-call (second expr) (third expr)))
                  (t (compile-binary-call (cdr expr) "Runtime.Elt"))))))
  (setf (gethash 'subseq h) (lambda (expr) (compile-subseq (cdr expr))))
  (setf (gethash 'make-array h) (lambda (expr) (compile-make-array (cdr expr))))
  (setf (gethash 'replace h) (lambda (expr) (compile-replace (cdr expr))))
  (setf (gethash 'reduce h)
        (lambda (expr)
          (let ((inline (%reduce-inline-form (cdr expr))))
            (if inline
                (compile-expr inline)
                (compile-named-call 'reduce (cdr expr))))))
  (setf (gethash 'concatenate h) (lambda (expr) (compile-concatenate (cdr expr))))
  (setf (gethash 'sort h)
        (lambda (expr)
          (if (cddr (cdr expr))
              (compile-named-call 'sort (cdr expr))
              (compile-binary-call (cdr expr) "Runtime.Sort"))))
  (setf (gethash 'stable-sort h)
        (lambda (expr)
          (if (cddr (cdr expr))
              (compile-named-call 'stable-sort (cdr expr))
              ;; Runtime.StableSort, not Runtime.Sort: the 2-arg fast path must
              ;; keep the order of elements the predicate calls equal.
              (compile-binary-call (cdr expr) "Runtime.StableSort"))))
  (setf (gethash 'reverse h) (lambda (expr) (compile-unary-call (cdr expr) "Runtime.Reverse" "REVERSE")))
  (setf (gethash 'coerce h) (lambda (expr) (compile-binary-call (cdr expr) (%overflow-entry "Runtime.Coerce"))))

  ;; (APPLY f a b ... list). One or two fixed arguments ahead of the list go to a
  ;; runtime entry that takes them positionally. The general rewrite below conses a
  ;; LIST* prefix per call, for a list APPLY then walks straight back apart.
  (setf (gethash 'apply h)
        (lambda (expr &aux (last-arg (car (last expr))))
          (if (and *rest-forward* (cddr expr) (eq last-arg (first *rest-forward*))
                   (eq (lookup-local last-arg) (second *rest-forward*))
                   (not (local-function-entry 'apply))
                   (<= (length (cddr expr)) 7))
              (%rest-forward-apply expr)
          (if (and (cddr expr) (consp last-arg) (eq (car last-arg) 'list)
                   (not (local-function-entry 'list))
                   (not (member 'list *notinline-functions* :test #'equal)))
              (compile-expr `(funcall ,@(butlast (cdr expr)) ,@(cdr last-arg)))
          (let* ((args (cdr expr))
                 (mode (and (<= 2 (length args) 4) (%call-site-mv-mode args)))
                 (code (cond
                         ((null (cddr args))
                          (compile-binary-call args (if mode "Runtime.ApplyM" "Runtime.Apply")))
                         ((null (cdddr args))
                          (compile-ternary-call args (if mode "Runtime.ApplySpread1M" "Runtime.ApplySpread1")))
                         ((null (cddddr args))
                          (compile-quaternary-call args (if mode "Runtime.ApplySpread2M" "Runtime.ApplySpread2")))
                         (t (compile-expr `(apply ,(car args) (list* ,@(cdr args))))))))
            ;; The value mode goes after the arguments, before the call.
            (if mode
                (append (butlast code) mode (last code))
                code))))))
  (setf (gethash 'maphash h)
        (lambda (expr)
          (let ((opened (%maphash-lambda-expansion (cdr expr))))
            (if opened
                (compile-expr opened)
                (compile-binary-call (cdr expr) "Runtime.Maphash")))))
  (setf (gethash '%hash-walk-begin h)
        (lambda (expr) (compile-unary-call (cdr expr) "Runtime.HashWalkBegin")))
  (setf (gethash '%hash-walk-next h)
        (lambda (expr) (compile-unary-call (cdr expr) "Runtime.HashWalkNext")))
  (setf (gethash '%hash-walk-key h)
        (lambda (expr) (compile-unary-call (cdr expr) "Runtime.HashWalkKey")))
  (setf (gethash '%hash-walk-value h)
        (lambda (expr) (compile-unary-call (cdr expr) "Runtime.HashWalkValue")))
  (setf (gethash '%hash-walk-end h)
        (lambda (expr) (compile-unary-call (cdr expr) "Runtime.HashWalkEnd")))
  (setf (gethash 'map h)
        (lambda (expr)
          (let ((opened (%map-nil-lambda-expansion (cdr expr))))
            (if opened
                (compile-expr opened)
                (compile-named-call (car expr) (cdr expr))))))
  ;; A literal LAMBDA opens into a loop (%MAP-LAMBDA-EXPANSION).
  (setf (gethash '%map-open h) #'compile-%map-open)
  (dolist (op '(mapc mapcan some every notany notevery))
    (setf (gethash op h)
          (lambda (expr)
            (let ((opened (%map-lambda-expansion (car expr) (cdr expr))))
              (if opened
                  (compile-expr opened)
                  (compile-named-call (car expr) (cdr expr)))))))
  (setf (gethash 'mapcar h)
        (lambda (expr)
          (let ((args (cdr expr))
                (opened (%map-lambda-expansion (quote mapcar) (cdr expr))))
            (cond
             (opened (compile-expr opened))
             ((cddr args)
                ;; Two lists is the common multi-list shape, and Runtime.Mapcar2
                ;; takes them as separate arguments: no array for the lists, and
                ;; none for the cursors MapcarN keeps. The same stack rule as below
                ;; applies, so the function and both lists go to temps first.
                (if (null (cdddr args))
                    (let ((fn-tmp (gen-local "MAPFN"))
                          (l1-tmp (gen-local "MAPL1"))
                          (l2-tmp (gen-local "MAPL2")))
                      `((:declare-local ,fn-tmp "LispObject")
                        (:declare-local ,l1-tmp "LispObject")
                        (:declare-local ,l2-tmp "LispObject")
                        ,@(let ((*in-tail-position* nil) (*in-mv-context* nil))
                            `(,@(compile-expr (first args)) (:stloc ,fn-tmp)
                              ,@(compile-expr (second args)) (:stloc ,l1-tmp)
                              ,@(compile-expr (third args)) (:stloc ,l2-tmp)))
                        (:ldloc ,fn-tmp) (:ldloc ,l1-tmp) (:ldloc ,l2-tmp)
                        (:call "Runtime.Mapcar2")))
                ;; Multi-list MAPCAR. Evaluate the function into a temp FIRST so the
                ;; stack is empty before compile-args-array compiles the list args.
                ;; Leaving the function value on the stack while a list arg expands
                ;; to code that opens a try-block (e.g. a LOOP ... COLLECT) violated
                ;; CIL's "stack must be empty at try-block entry" rule and produced
                ;; invalid IL ("CLR detected an invalid program").
                (let ((fn-tmp (gen-local "MAPFN"))
                      (arr-tmp (gen-local "MAPARR")))
                  `((:declare-local ,fn-tmp "LispObject")
                    ,@(let ((*in-tail-position* nil) (*in-mv-context* nil))
                        (compile-expr (car args)))
                    (:stloc ,fn-tmp)
                    ;; Build the list-args array with an empty operand stack
                    ;; (compile-args-array already pre-evaluates each arg to a temp),
                    ;; then stash it so neither the function value nor a partial array
                    ;; sits on the stack while a LOOP arg opens its try-block.
                    (:declare-local ,arr-tmp "LispObject[]")
                    ,@(compile-args-array (cdr args))
                    (:stloc ,arr-tmp)
                    (:ldloc ,fn-tmp)
                    (:ldloc ,arr-tmp)
                    (:call "Runtime.MapcarN")))))
             (t (compile-binary-call args "Runtime.Mapcar"))))))

  ;; Property list
  (setf (gethash 'get h)
        (lambda (expr)
          (let* ((args (cdr expr)) (nargs (length args)))
            (cond
              ((< nargs 2) (compile-static-program-error (format nil "GET: too few arguments: ~D (expected at least 2)" nargs)))
              ((> nargs 3) (compile-static-program-error (format nil "GET: too many arguments: ~D (expected at most 3)" nargs)))
              (t `(,@(compile-value-args (list (first args) (second args) (third args)))
                   (:call "Runtime.GetProp")))))))
  (setf (gethash 'put-prop h)
        (lambda (expr)
          `(,@(compile-value-arg (cadr expr))
            ,@(compile-value-arg (caddr expr))
            ,@(compile-value-arg (cadddr expr))
            (:call "Runtime.PutProp"))))
  (setf (gethash 'remprop h) (lambda (expr) (compile-binary-call (cdr expr) "Runtime.Remprop")))
  (setf (gethash 'copy-symbol h)
        (lambda (expr)
          (let ((args (cdr expr)))
            (cond ((= (length args) 1) (compile-unary-call args "Runtime.CopySymbol"))
                  ((= (length args) 2) (compile-binary-call args "Runtime.CopySymbolFull"))
                  (t (compile-static-program-error (format nil "COPY-SYMBOL: wrong number of arguments: ~a" (length args))))))))

  ;; Hash table
  (setf (gethash 'make-hash-table h)
        (lambda (expr)
          ;; Open-coded only for () and (:TEST x). Anything else, including a
          ;; key that is computed rather than written as a keyword, goes
          ;; through the function, which evaluates every argument and parses
          ;; the keywords at run time.
          (let* ((args (cdr expr))
                 (test-only (and (= (length args) 2) (eq (first args) :test)))
                 (test-expr (and test-only (second args)))
                 (has-other-kw (and args (not test-only))))
            (cond
              ;; Any keyword other than :test -> use variadic function path
              ;; (keeps SYNCHRONIZED handling in the registered LispFunction)
              (has-other-kw
               (compile-named-call 'make-hash-table (cdr expr)))
              (test-only
               (let ((literal-name
                      (cond
                        ((and (consp test-expr) (eq (car test-expr) 'function)) (symbol-name (cadr test-expr)))
                        ((and (consp test-expr) (eq (car test-expr) 'quote)) (symbol-name (cadr test-expr)))
                        (t nil))))
                 (if literal-name
                     `((:load-sym-keyword ,literal-name) (:call "Runtime.MakeHashTable"))
                     `(,@(compile-value-arg test-expr) (:call "Runtime.MakeHashTable")))))
              (t '((:call "Runtime.MakeHashTable0")))))))
  (setf (gethash 'gethash h) (lambda (expr) (compile-gethash (cdr expr))))
  (setf (gethash 'puthash h) (lambda (expr) (compile-puthash (cdr expr))))
  (setf (gethash 'remhash h) (lambda (expr) (compile-binary-call (cdr expr) "Runtime.Remhash")))

  ;; Values
  (setf (gethash 'values h) (lambda (expr) (compile-values-call (cdr expr))))
  ;; (%mv-capture FORM): evaluate FORM keeping its values, stash them in the
  ;; per-thread bind snapshot and leave the primary value. (%mv-nth I) then reads
  ;; the I-th. MULTIPLE-VALUE-BIND uses the pair instead of building a list.
  (setf (gethash '%mv-capture h)
        (lambda (expr)
          (let ((form (cadr expr)))
            `((:call "MultipleValues.Reset")
              ,@(%compile-for-capture form)
              (:call "MultipleValues.CaptureForBind")))))
  (setf (gethash '%mv-nth h)
        (lambda (expr)
          (if (and (= (length expr) 2) (typep (cadr expr) '(integer 0 1000)))
              `((:ldc-i4 ,(cadr expr)) (:call "MultipleValues.BindNthI"))
              (compile-unary-call (cdr expr) "MultipleValues.BindNth"))))
  ;; NTH-VALUE reads the value from the capture; a variable index is evaluated first.
  (setf (gethash 'nth-value h)
        (lambda (expr)
          (let ((n (cadr expr))
                (form (caddr expr)))
            (cond
              ;; Value zero is the primary value, so in single-value position the
              ;; form can be compiled as itself and the other values dropped.
              ((and (eql n 0) (not *in-mv-context*) (not *in-tail-position*))
               (compile-expr form))
              ((and (integerp n) (<= 0 n))
               `((:call "MultipleValues.Reset")
                 ;; FORM's values are read the moment it returns.
                 ,@(%compile-for-capture form)
                 (:ldc-i4 ,n)
                 (:call "Runtime.NthValueOf")))
              (t
               (let ((idx (gen-local "NVN")))
                 `((:declare-local ,idx "LispObject")
                   ,@(let ((*in-tail-position* nil) (*in-mv-context* nil))
                       (compile-for-single-value n))
                   (:stloc ,idx)
                   (:call "MultipleValues.Reset")
                   ,@(%compile-for-capture form)
                   (:ldloc ,idx)
                   (:call "Runtime.NthValueOfVariable"))))))))

  (setf (gethash 'multiple-value-list h)
        (lambda (expr)
          `((:call "MultipleValues.Reset")
            ,@(%compile-for-capture (cadr expr))
            (:call "Runtime.MultipleValuesList1"))))

  ;; Shorthand
  (setf (gethash '1+ h)
        (lambda (expr)
          (cond
            ((and (= (length (cdr expr)) 1)
                  (fixnum-typed-p (cadr expr))
                  (fixnum-arith-unboxed-safe-p expr))
             ;; Native: unbox arg, add 1, box
             `(,@(compile-as-long (cadr expr))
               (:ldc-i8 1) (:add)
               (:call "Fixnum.Make")))
            ;; An operand that is already a raw int64 (a FIXNUM-declared parameter, a proven slot): the promoting add, as
            ;; (+ x 1) takes, not a box of the operand for the generic INCREMENT to take apart again.
            ((and (= (length (cdr expr)) 1)
                  (fixnum-binop-native-p '+ (list (cadr expr) 1)))
             (compile-fixnum-binop (list (cadr expr) 1) :add))
            ((= (length (cdr expr)) 1)
             (compile-unary-call (cdr expr) "Runtime.Increment" "1+"))
            (t (compile-named-call '1+ (cdr expr))))))
  (setf (gethash '1- h)
        (lambda (expr)
          (cond
            ((and (= (length (cdr expr)) 1)
                  (fixnum-typed-p (cadr expr))
                  (fixnum-arith-unboxed-safe-p expr))
             `(,@(compile-as-long (cadr expr))
               (:ldc-i8 1) (:sub)
               (:call "Fixnum.Make")))
            ((and (= (length (cdr expr)) 1)
                  (fixnum-binop-native-p '- (list (cadr expr) 1)))
             (compile-fixnum-binop (list (cadr expr) 1) :sub))
            ((= (length (cdr expr)) 1)
             (compile-unary-call (cdr expr) "Runtime.Decrement" "1-"))
            (t (compile-named-call '1- (cdr expr))))))
  ;; (%narrow-int-range VAR LO HI STATEMENT...): the body of a counting loop (see %NARROW-INDUCTION-FORMS),
  ;; compiled with VAR known to be in LO..HI, a narrower range than its declaration.
  (setf (gethash '%narrow-int-range h)
        (lambda (expr)
          (destructuring-bind (var lo hi &rest statements) (cdr expr)
            (let* ((key (and (symbolp var) (lookup-local var)))
                   (*cstate* (if key
                                 (cstate-with *cstate*
                                   +cs-small-int-locals+
                                   (acons key (cons lo hi) (cstate-small-int-locals)))
                                 *cstate*)))
              ;; Statements of a tagbody: each is compiled for effect, as COMPILE-TAGBODY does.
              `(,@(let ((*in-tail-position* nil) (*in-mv-context* nil))
                    (loop for s in statements append (compile-and-pop s)))
                ,@(emit-nil))))))
  ;; %dotimes-1+: increment emitted by the dotimes expansion for a
  ;; fixnum-declared counter. The macro asserts (from loop structure: the
  ;; increment site is only reached while counter < limit <= int64-max) that
  ;; the result fits int64, so a fixnum-typed counter takes the raw add path
  ;; without needing a +1-widened range proof. A counter that is NOT
  ;; fixnum-typed here (e.g. captured by a closure, hence boxed) falls back to
  ;; the generic promoting increment.
  (setf (gethash '%dotimes-1+ h)
        (lambda (expr)
          (if (and (= (length (cdr expr)) 1)
                   (fixnum-typed-p (cadr expr)))
              `(,@(compile-as-long (cadr expr))
                (:ldc-i8 1) (:add)
                (:call "Fixnum.Make"))
              (compile-unary-call (cdr expr) "Runtime.Increment" "1+"))))
  ;; %dotimes-limit: the DOTIMES count, evaluated once before the loop and
  ;; clamped into int64 (Runtime.DotimesLimit), so the loop test is a raw
  ;; compare. As an object only when the limit slot is not native.
  ;; %require-real: its argument, checked to be a real number (see DOTIMES).
  (setf (gethash '%require-real h)
        (lambda (expr) (compile-unary-call (cdr expr) "Runtime.RequireReal" "%REQUIRE-REAL")))
  (setf (gethash '%make-string-chars h)
        (lambda (expr) (compile-binary-call (cdr expr) "Runtime.MakeStringChars")))
  (setf (gethash '%dotimes-limit h)
        (lambda (expr)
          `(,@(compile-value-arg (cadr expr))
            (:call "Runtime.DotimesLimit")
            (:call "Fixnum.Make"))))
  ;; %loop-limit-floor: the same for a LOOP limit whose test changes at the
  ;; floor of a non-integer (up inclusive, down exclusive).
  (setf (gethash '%loop-limit-floor h)
        (lambda (expr)
          `(,@(compile-value-arg (cadr expr))
            (:call "Runtime.LoopLimitFloor")
            (:call "Fixnum.Make"))))

  ;; %loop-by: LOOP's BY value, checked to be a positive real.
  (setf (gethash '%loop-by h)
        (lambda (expr)
          (compile-unary-call (cdr expr) "Runtime.LoopBy" "%LOOP-BY")))

  ;; Special forms
  (setf (gethash 'if h) (lambda (expr) (compile-if (cdr expr))))
  (setf (gethash 'when h) (lambda (expr) (compile-expr `(if ,(cadr expr) (progn ,@(cddr expr))))))
  (setf (gethash 'unless h) (lambda (expr) (compile-expr `(if ,(cadr expr) nil (progn ,@(cddr expr))))))
  (setf (gethash 'cond h) (lambda (expr) (compile-cond (cdr expr))))
  (setf (gethash 'and h) (lambda (expr) (compile-and (cdr expr))))
  (setf (gethash 'or h) (lambda (expr) (compile-or (cdr expr))))
  ;; progn preserves top-level-ness per CLHS 3.2.3.1
  (setf (gethash 'progn h) (lambda (expr) (let ((*at-toplevel* *compile-was-toplevel*)) (compile-progn (cdr expr)))))
  (setf (gethash 'let h)
        (lambda (expr)
          (let ((bad (%malformed-let-binding (cadr expr)))
                (dup (%duplicate-let-variable (cadr expr))))
            (if (or bad dup)
                (compile-static-program-error
                 (if bad
                     (format nil "LET: malformed binding ~S" bad)
                     (format nil "LET: the variable ~S is bound twice" dup)))
                (or (try-compile-sign-wrap expr)
                    (let* ((*let-subst-size-memo* (or *let-subst-size-memo* (list nil)))
                           (bindings (%declared-special-bindings
                                      (%safety3-typed-bindings (cadr expr) (cddr expr))))
                           (body (%declared-bindings-checked-body bindings (cddr expr)))
                           (form (or (let-scalar-replace-struct bindings body)
                                     (let-substitute-single-reads bindings body))))
                      (if form
                          (compile-expr form)
                          (compile-let bindings body nil))))))))
  (setf (gethash 'let* h)
        (lambda (expr)
          (let ((bad (%malformed-let-binding (cadr expr))))
            (if bad
                (compile-static-program-error (format nil "LET*: malformed binding ~S" bad))
                (let* ((*let-subst-size-memo* (or *let-subst-size-memo* (list nil)))
                       (bindings (%declared-special-bindings
                                  (%safety3-typed-bindings (cadr expr) (cddr expr))))
                       (body (%declared-bindings-checked-body bindings (cddr expr)))
                       (form (and (consp bindings) (null (cdr bindings))
                                  (or (let-scalar-replace-struct bindings body)
                                      (let-substitute-single-reads bindings body)))))
                  (if form
                      (compile-expr form)
                      (compile-let-star bindings body)))))))
  (setf (gethash 'setq h)
        (lambda (expr)
          (let ((pairs (cdr expr)))
            (if (null pairs)
                (emit-nil)
                (if (<= (length pairs) 2)
                    (compile-setq (first pairs)
                                  (%declared-special-value (first pairs) (second pairs)))
                    (let ((forms '()))
                      (loop while pairs
                            do (push `(setq ,(pop pairs) ,(pop pairs)) forms))
                      (compile-progn (nreverse forms))))))))
  (setf (gethash 'lambda h) (lambda (expr) (compile-function-special expr)))
  ;; (%with-safety N form...): FORMs compiled at the SAFETY quality N, as the body of a lambda that
  ;; declares it is (a lambda applied in place keeps its policy).
  (setf (gethash '%with-safety h)
        (lambda (expr)
          (let* ((n (cadr expr))
                 (*function-safety* n)
                 (*cstate* (cstate-with *cstate* +cs-no-safepoint+ (eql n 0))))
            (compile-progn (cddr expr)))))
  (setf (gethash 'funcall h) (lambda (expr) (compile-funcall (cdr expr))))
  (setf (gethash 'defun h) #'compile-defun-toplevel)
  ;; %inline-cs-spliced: dotnet-cs:inline-cs macro expansion target.
  ;; Form: (%inline-cs-spliced ((arg1 arg2 ...)) :returns long ((:LDARG-0) ...))
  ;;   ARGN are Lisp value forms (compiled to LispObject Fixnum).
  ;;   The instr-list comes from (dotnet-cs:disassemble-cs ...) at macro
  ;;   expansion time: opcodes like (:LDARG-0) refer to the corresponding
  ;;   ARGN. We unbox each arg to int64, store in a fresh local, rewrite
  ;;   the C# IL with %INLINE-CS-TRANSLATE, and box the final stack-top via
  ;;   Fixnum.Make. Only fixnum bindings + fixnum
  ;;   return are supported for the MVP. Other types throw.
  ;; Use the DOTCL-INTERNAL symbol so Startup.Sym at runtime returns
  ;; the same Symbol instance that the macro-expanded user form refers to.
  (setf (gethash (intern "%INLINE-CS-SPLICED" "DOTCL-INTERNAL") h)
        (lambda (expr)
          (let* ((args (cadr expr))
                 (returns-kw (caddr expr))      ; :returns
                 (returns-type (cadddr expr))   ; long (must be :returns long)
                 (instrs (car (cddddr expr))))  ; the SIL instruction list
            (unless (eq returns-kw :returns)
              (error "%inline-cs-spliced: missing :returns keyword"))
            (unless (or (eq returns-type 'long) (string= (symbol-name returns-type) "LONG"))
              (error "%inline-cs-spliced: only :returns long supported (got ~S)" returns-type))
            (let* ((arg-locals (loop for i from 0 below (length args)
                                     collect (gen-local (format nil "INLINE_~A" i))))
                   (prelude '()))
              ;; Prelude: compile each arg, unbox to int64, stloc to local
              (loop for a in args
                    for tk in arg-locals
                    do (setf prelude
                             (append prelude
                                     `((:declare-local ,tk "Int64")
                                       ,@(let ((*in-tail-position* nil)
                                               (*in-mv-context* nil))
                                           (compile-expr a))
                                       (:unbox-fixnum)
                                       (:stloc ,tk)))))
              (append prelude
                      (%inline-cs-translate instrs arg-locals)
                      ;; Box the final int64 to LispObject Fixnum
                      `((:call "Fixnum.Make")))))))
  (setf (gethash 'block h) (lambda (expr) (compile-block (cadr expr) (cddr expr))))
  (setf (gethash 'return-from h) (lambda (expr) (compile-return-from (cadr expr) (if (cddr expr) (caddr expr) nil))))
  (setf (gethash 'tagbody h) (lambda (expr) (compile-tagbody (cdr expr))))
  (setf (gethash 'go h) (lambda (expr) (compile-go (cadr expr))))
  (setf (gethash 'unwind-protect h) (lambda (expr) (compile-unwind-protect (cadr expr) (cddr expr))))
  (setf (gethash 'catch h) (lambda (expr) (compile-catch (cadr expr) (cddr expr))))
  (setf (gethash 'throw h) (lambda (expr) (compile-throw (cadr expr) (caddr expr))))
  (setf (gethash 'function h) (lambda (expr) (compile-function-special (cadr expr))))
  (setf (gethash 'flet h) (lambda (expr) (compile-flet (cadr expr) (cddr expr))))
  (setf (gethash 'labels h) (lambda (expr) (compile-labels (cadr expr) (cddr expr))))
  ;; macrolet and symbol-macrolet preserve top-level-ness per CLHS 3.2.3.1
  (setf (gethash 'macrolet h)
        (lambda (expr) (let ((*at-toplevel* *compile-was-toplevel*)) (compile-macrolet (cadr expr) (cddr expr)))))
  (setf (gethash 'symbol-macrolet h)
        (lambda (expr) (let ((*at-toplevel* *compile-was-toplevel*)) (compile-symbol-macrolet (cadr expr) (cddr expr)))))
  (setf (gethash 'define-symbol-macro h)
        (lambda (expr)
          (let ((name (cadr expr)) (expansion (caddr expr)))
            ;; Only a top-level defining macro has a compile-time effect (CLHS 3.2.3.1.1).
            (when (and *compile-was-toplevel* (not (%symbol-macro-name-conflicts-p name)))
              (setf (gethash name *global-symbol-macros*) expansion)
              (incf *global-symbol-macros-epoch*))
            (compile-expr `(%register-symbol-macro-rt ',name ',expansion)))))
  (dolist (sym '(defvar defparameter defconstant))
    (let ((sym sym))
      (setf (gethash sym h)
            (lambda (expr)
              (compile-defvar (cadr expr) (caddr expr) (not (null (cddr expr)))
                              (eq sym 'defvar) (eq sym 'defconstant) (cadddr expr))))))
  ;; (THE FIXNUM (+ A B)) and the other two-operand fixnum ops.
  ;;
  ;; The range prover cannot show that FIXNUM + FIXNUM fits int64 -- the sum
  ;; spans one bit more -- so adding two values known only to be fixnums always
  ;; fell to the generic promoting RUNTIME.ADD, boxing both operands and the
  ;; result. That is the right answer for a bare (+ A B), whose result may
  ;; legitimately be a bignum.
  ;;
  ;; THE is different from a variable declaration: it is the writer's assertion
  ;; about THIS result, so it licenses the native path the proof cannot reach.
  ;; SAFETY 0 believes it and emits the raw int64 op -- a violated assertion
  ;; wraps, which is what the standard leaves undefined. SAFETY 1 and up
  ;; computes the same op with an overflow check and signals a TYPE-ERROR when
  ;; the result the writer called a FIXNUM turns out not to be one, so the
  ;; assertion is never silently wrong.
  ;;
  ;; Declines when the range proof already succeeds: that case has its own
  ;; native lowering through COMPILE-ADD, and taking it over here would change
  ;; code generation for expressions this is not about.
  (setf (gethash 'the h)
        (lambda (expr)
          (let ((form (caddr expr)))
            (warn-invalid-constant-type-spec (cadr expr))
            (cond
              ((and (fixnum-typed-p expr)
                    (or (checked-long-arith-p form)
                        ;; At SAFETY 0 the THE is trusted: (the fixnum (+ a b c)) is exact whatever the partial sums do, so
                        ;; the sum of three or more fixnum operands is computed by wrapping adds, the way two are.
                        (and (compiling-at-safety-0-p)
                             (consp form) (member (car form) (quote (+ - *))) (> (length form) 3)
                             (not (local-function-entry (car form)))
                             (fixnum-wrap-typed-p form)))
                    (not (fixnum-arith-unboxed-safe-p form))
                    ;; FLOOR/TRUNCATE also answer a remainder; the native lane has only the quotient.
                    (or (not (member (car (fold-nary-arith form)) '(floor truncate)))
                        (and (not *in-mv-context*) (not *in-tail-position*))))
               `(,@(if (compiling-at-safety-0-p)
                       (compile-as-long form)
                       (compile-checked-long-arith form))
                 (:call "Fixnum.Make")))
              ;; (the double-float (sqrt x)) over a double argument. The
              ;; declaration is what makes the result's type known -- SQRT of a
              ;; negative double is a COMPLEX -- so this is the one place that
              ;; can lower the call at all. Without it the call was generic and
              ;; its argument had to be boxed to make it, which is what a
              ;; declared double computation pays for a square root.
              ((and (double-float-typed-p expr) (double-sqrt-form-p form))
               `(,@(compile-as-double form) (:newobj "DoubleFloat")))
              ((and (not (compiling-at-safety-0-p))
                    (%the-checked-array-type-p (cadr expr))
                    (not (%the-array-proven-p form (cadr expr))))
               ;; LAST is the array that passed here last; the call takes it by
               ;; reference so it stays in memory, not in a register a loop needs.
               ;; The form keeps its values: the check reads the primary one.
               (let ((v (gen-local "THEV")) (last (gen-local "THEOK")) (ok (gen-label "THEOK"))
                     (code (let ((*in-mv-context* (or *in-mv-context* *in-tail-position*))
                                 (*in-tail-position* nil)
                                 (*mv-expect-args* (%mv-expect-for expr form)))
                             (compile-expr form))))
                 `((:declare-local ,v "LispObject") (:declare-local ,last "LispObject")
                   ,@code (:stloc ,v)
                   ,@(when (%the-array-check-cacheable-p (cadr expr))
                       `((:ldloc ,v) (:ldloc ,last) (:beq ,ok)))
                   (:ldloc ,v) ,@(%the-array-check-instrs (cadr expr) last)
                   (:label ,ok) (:ldloc ,v))))
              ;; Safe code (SAFETY 3, CLHS 1.4.2) signals a TYPE-ERROR for a value that is not of
              ;; the type THE asserts. Only there: at the default safety THE is trusted, so no
              ;; code is added to anything compiled without an explicit (SAFETY 3).
              ((and (compiling-at-safety-3-p)
                    (not (member (cadr expr) '(t *))))
               (let ((vals (gensym "THEVALS")))
                 (compile-expr
                  `(let ((,vals (multiple-value-list ,form)))
                     ,@(if (and (consp (cadr expr)) (eq (car (cadr expr)) 'values))
                           (%the-values-checks vals (cdr (cadr expr)))
                           `((unless (typep (car ,vals) ',(%the-check-type (cadr expr)))
                               (error 'type-error :datum (car ,vals) :expected-type ',(cadr expr)))))
                     (values-list ,vals)))))
              (t (let ((*mv-expect-args* (%mv-expect-for expr form)))
                   (compile-expr form)))))))
  (setf (gethash 'load-time-value h)
        (lambda (expr)
          (let* ((site (and *ltv-sites* (gethash expr *ltv-sites*)))
                 (ltv-id (if (integerp site) site (%next-ltv-id)))
                 (mod-id *current-module-id*))
            (when (and *ltv-sites* (null site) (not *ltv-eval-now*))
              (setf (gethash expr *ltv-sites*) ltv-id))
            (cond
              ;; (LOAD-TIME-VALUE C) of a constant variable C: evaluating C at
              ;; load time or here gives the same object, so read C itself and
              ;; skip the slot. ironclad's INLINE STREEBOG-AX holds its table this
              ;; way, and every one of its 640 expansions in STREEBOG-G read the
              ;; slot through a full call.
              ((%ltv-constant-symbol-p (cadr expr))
               (compile-expr (cadr expr)))
              ;; COMPILE and a compiling EVAL run the form now and treat the
              ;; result as a literal.
              (*ltv-eval-now*
               (let ((cell (or (and (consp site) site)
                               (let ((c (list (eval (cadr expr)))))
                                 (when *ltv-sites* (setf (gethash expr *ltv-sites*) c))
                                 c))))
                 (compile-expr `(quote ,(car cell)))))
              ;; In a fasl, CLHS LOAD-TIME-VALUE: the form is evaluated when the
              ;; file is loaded, every time it is loaded. COMPILE-TOPLEVEL runs
              ;; the evaluation ahead of the top level form, and the code here
              ;; reads the slot once and keeps it in a field of the loaded fasl.
              ((and mod-id *ltv-hoisted*)
               (unless (integerp site)
                 (push `(%set-ltv-slot-in ,mod-id ,ltv-id ,(cadr expr)) (car *ltv-hoisted*)))
               `((:load-const-cached ,(let ((*in-tail-position* nil) (*in-mv-context* nil))
                                        (compile-expr `(%get-ltv-slot-in ,mod-id ,ltv-id))))))
              (mod-id
                ;; Per-module namespaced LTV: prevents cross-run slot ID collisions
                (compile-expr `(if (%has-ltv-slot-in ,mod-id ,ltv-id)
                                   (%get-ltv-slot-in ,mod-id ,ltv-id)
                                   (%set-ltv-slot-in ,mod-id ,ltv-id ,(cadr expr)))))
              (t
                ;; Legacy path (eval, compile without compile-file context)
                (compile-expr `(if (%has-ltv-slot ,ltv-id)
                                   (%get-ltv-slot ,ltv-id)
                                   (%set-ltv-slot ,ltv-id ,(cadr expr)))))))))
  (setf (gethash 'declare h) (lambda (expr) (declare (ignore expr)) (emit-nil)))
  (setf (gethash 'declaim h) #'compile-declaim-form)
  ;; eval-when preserves top-level-ness per CLHS 3.2.3.1
  (setf (gethash 'eval-when h)
        (lambda (expr) (let ((*at-toplevel* *compile-was-toplevel*)) (compile-eval-when (cadr expr) (cddr expr)))))
  (setf (gethash 'multiple-value-call h)
        (lambda (expr)
          (let ((bind (%mv-call-lambda-bind expr))
                (rf (and *rest-forward* (not (local-function-entry 'multiple-value-call))
                         (not (local-function-entry 'values-list))
                         (%mvc-values-list-pair expr (first *rest-forward*)))))
            (cond
              ((and rf (eq (lookup-local (first *rest-forward*)) (second *rest-forward*)))
               (%rest-forward-mvc expr rf))
              ;; The portable MULTIPLE-VALUE-BIND shape: bind straight from the
              ;; values, as the MULTIPLE-VALUE-BIND macro does.
              (bind (compile-expr bind))
              ;; One values form: call the function on the bind snapshot.
              ((and (cddr expr) (null (cdddr expr)))
               (let ((mode (%call-site-mv-mode (cdr expr)))
                     (fn-key (gen-local "MVCF")))
                 `(,@(let ((*in-tail-position* nil)) (compile-for-single-value (cadr expr)))
                   (:declare-local ,fn-key "LispObject")
                   (:stloc ,fn-key)
                   (:call "MultipleValues.Reset")
                   ,@(%compile-for-capture (caddr expr))
                   (:call "MultipleValues.CaptureForBind")
                   (:pop)
                   (:ldloc ,fn-key)
                   ,@(or mode '((:ldc-i4 0)))
                   (:call "MultipleValues.CallBound"))))
              (t
                (let* ((fn-form (cadr expr)) (arg-forms (cddr expr)) (fn-var (gensym "MVC-FN")))
                  (compile-expr
                   `(let ((,fn-var ,fn-form))
                      (apply ,fn-var
                             (append ,@(mapcar (lambda (a) `(multiple-value-list ,a)) arg-forms)))))))))))
  (setf (gethash 'multiple-value-prog1 h)
        (lambda (expr) (compile-multiple-value-prog1 (cadr expr) (cddr expr))))

  nil) ; end compile-form handler registration

(defun %locally-array-rebinding (expr)
  "(LOCALLY (DECLARE (TYPE (SIMPLE-ARRAY ...) V)) BODY...) for a local V the body neither assigns nor
   closes over: the same form as (LET ((V V)) (DECLARE (TYPE ... V)) (LOCALLY REST-DECLS BODY...)), so the
   array type is a declaration of a binding and the compiler reads the elements through the raw paths of
   a declared array local (a LOCALLY declaration alone does not register one). NIL when there is nothing
   to rebind."
  (let ((decls '()) (rest (cdr expr)) (rebind '()) (kept '()))
    (loop while (and rest (consp (car rest)) (eq (caar rest) 'declare))
          do (push (pop rest) decls))
    (setf decls (nreverse decls))
    (when (and decls (not *cross-compiling*))
      (dolist (d decls)
        (let ((keep '()))
          (dolist (spec (cdr d))
            (let ((vars (and (consp spec) (eq (car spec) 'type) (consp (cdr spec)) (cddr spec)))
                  (ty (and (consp spec) (eq (car spec) 'type) (consp (cdr spec)) (%typexpand-for-range (cadr spec)))))
              (if (and vars ty (consp ty) (eq (car ty) 'simple-array)
                       (every (lambda (v) (and (symbolp v) v (not (member v *specials*)) (not (special-var-p v))
                                               (lookup-local v) (not (boxed-var-p v))))
                              vars))
                  (dolist (v vars) (push (cons v (cadr spec)) rebind))
                  (push spec keep))))
          (when keep (push (cons 'declare (nreverse keep)) kept))))
      (when rebind
        (setf rebind (nreverse rebind))
        (multiple-value-bind (mutated captured)
            (find-mutated-and-captured-vars rest (mapcar (lambda (b) (var-name (car b))) rebind))
          (unless (or mutated captured)
            `(let ,(mapcar (lambda (b) (list (car b) (car b))) rebind)
               (declare ,@(mapcar (lambda (b) `(type ,(cdr b) ,(car b))) rebind))
               (locally ,@(nreverse kept) ,@rest))))))))

(defun %reduce-inline-form (args)
  "(REDUCE #'(LAMBDA (A B) BODY...) SEQ :INITIAL-VALUE INIT) as a loop over SEQ when it is a vector, with the
   lambda applied in place: the accumulator is a local the compiler can type, and no function is called per
   element. A sequence that is not a vector takes the call. NIL for any other form of the call."
  (let ((fn (first args)))
    (when (and (= (length args) 4)
               (not (local-function-entry 'reduce))
               (not *cross-compiling*)
               (consp fn) (eq (car fn) 'function)
               (consp (cdr fn)) (null (cddr fn))
               (consp (cadr fn)) (eq (car (cadr fn)) 'lambda)
               (consp (cddr args)) (eq (third args) :initial-value)
               (let ((ll (cadr (cadr fn))))
                 (and (= (length ll) 2) (every (lambda (p) (and (symbolp p) p (not (member p lambda-list-keywords))
                                                                 (not (keywordp p))))
                                               ll)
                      (not (eq (first ll) (second ll)))
                      (not (global-special-p (first ll))) (not (global-special-p (second ll)))))
               (%form-size-within-p (cddr (cadr fn)) 200)
               (not (%tree-mentions-p (cddr (cadr fn)) (list (quote lambda) (quote function) (quote flet) (quote labels) (quote macrolet) (quote symbol-macrolet) (quote loop) (quote handler-bind) (quote handler-case) (quote return-from) (quote return) (quote go) (quote tagbody) (quote block))))
               ;; A user macro or a symbol macro can hide a RETURN, which the loop's NIL block
               ;; would catch, or a closure, which would see the accumulator of later steps.
               (not (%let-subst-hidden-reads-p (cons (quote progn) (cddr (cadr fn)))))
               ;; A SPECIAL parameter is bound dynamically for each call.
               (notany (lambda (f)
                         (and (consp f) (eq (car f) (quote declare))
                              (some (lambda (s) (and (consp s) (eq (car s) (quote special)))) (cdr f))))
                       (cddr (cadr fn))))
      (let* ((seq (gensym "RSEQ")) (i (gensym "RI"))
             (acc (first (cadr (cadr fn))))
             (elt (second (cadr (cadr fn))))
             (init (gensym "RINIT"))
             ;; The declared types of the parameters are checked at each step, as a call
             ;; checks them. A documentation string does not belong in the LET below.
             (body (insert-simple-decl-checks
                    (loop for (f . more) on (cddr (cadr fn))
                          unless (and (stringp f) more) collect f)
                    (list acc elt) :tco-label nil)))
        ;; The accumulator is the lambda's own first parameter, a variable of the loop: its type is then
        ;; worked out from the assignments, as for a hand-written loop.
        `(let* ((,seq ,(second args)) (,init ,(fourth args)))
           (if (vectorp ,seq)
               (let ((,acc ,init))
                 (dotimes (,i (length ,seq) ,acc)
                   (setq ,acc (let ((,elt (aref ,seq ,i)))
                               ,@body))))
               (funcall (function reduce) ,fn ,seq :initial-value ,init)))))))

;;; The AMOP accessor generic functions (SLOT-DEFINITION-NAME, CLASS-SLOTS, ...): a call with one argument
;;; goes to Runtime.ProtocolCall1, which runs the default method's function directly while the generic
;;; function holds only that method. The runtime lists the functions (nothing is registered when the
;;; compiler runs without it, as in the cross-compile).
(let* ((pkg (find-package "DOTCL"))
       (names-fn (and pkg (find-symbol "%PROTOCOL-FAST-NAMES" pkg)))
       (h *compile-form-handlers*))
  (when (and names-fn (fboundp names-fn))
    (dolist (entry (funcall names-fn nil))
      (let ((id (cdr entry)))
        (setf (gethash (car entry) h)
              (lambda (expr)
                (if (= (length (cdr expr)) 1)
                    (compile-binary-call (list id (cadr expr)) "Runtime.ProtocolCall1")
                    (compile-named-call (car expr) (cdr expr)))))))))
