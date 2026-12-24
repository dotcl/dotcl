;;; cil-forms.lisp: Special forms, functions, control flow
;;; Part of the CIL compiler (A2 instruction list architecture)

(in-package :dotcl.cil-compiler)

;;; Per-compilation dynamic state (TCO state, typed-local tracking, etc.) is
;;; declared in cil-compiler.lisp: see the
;;; "--- Per-compilation dynamic state ---" section there.

(defun %local-var-marker (key var &optional rep)
  "Debug annotations for the binding of source variable VAR in slot KEY, to be
   placed right after the slot is stored:
   - under *EMIT-SOURCE-LINES*, (:local-var KEY sourcename) names the slot for the
     PDB, so an out-of-process debugger's Locals window shows the source name;
   - under *EMIT-FRAME-LOCALS*, (:frame-set sourcename KEY) stores the value into
     the body's runtime DebugFrame, so the in-process debugger can read it by name.
   Both are NIL by default. Skipped for uninterned symbols (gensyms introduced by
   macroexpansion, e.g. dotimes's limit) so only user-written variables show up.
   REP describes the slot's representation: NIL for a plain LispObject slot,
   otherwise :BOX (a boxed cell) or :LONG/:DOUBLE/:SINGLE/:DECIMAL/:CHAR (a
   native-rep slot)."
  (when (and (symbolp var) (symbol-package var))
    (append
     (when *emit-source-lines*
       `((:local-var ,key ,(var-name var))))
     (%frame-set-instrs key var rep))))

(defun %frame-set-instrs (key var &optional rep)
  "Under *EMIT-FRAME-LOCALS*, the store recording slot KEY's current value in the
   body's DebugFrame under source variable VAR's name; otherwise NIL. Emitted right
   after every write to the slot, the binding (via %LOCAL-VAR-MARKER) and each
   later assignment, because the frame holds values, not slots: without the
   assignment stores a mutated variable would keep showing what it was bound to.
   Same REP restriction and uninterned-symbol skip as %LOCAL-VAR-MARKER."
  (when (and *emit-frame-locals*
             (symbolp var) (symbol-package var))
    ;; A box slot records the CELL, not its contents: every closure that shares the
    ;; variable mutates that one cell, so the frame stays current with no store of
    ;; its own at each mutation site. The read side dereferences it. A native-rep
    ;; slot holds a raw long/double/single, which the assembler boxes into the
    ;; corresponding Lisp object on the way into the frame.
    `((,(ecase rep
         ((nil) :frame-set)
         (:box :frame-set-box)
         (:long :frame-set-long)
         (:double :frame-set-double)
         (:single :frame-set-single)
         (:decimal :frame-set-decimal)
         (:char :frame-set-char))
       ,(var-name var) ,key))))

(defun %frame-set-instrs-for-key (key &optional rep)
  "Like %FRAME-SET-INSTRS but for a writer that knows only the slot: the owning
   variable is recovered from *LOCALS*. NIL when no user variable owns KEY (a
   compiler temp, or a slot from another body's scope)."
  (when *emit-frame-locals*
    (let ((entry (rassoc key (cstate-locals) :test #'equal)))
      (when entry (%frame-set-instrs key (car entry) rep)))))

(defun %frame-enter-instrs (&optional fn-name)
  "Under *EMIT-FRAME-LOCALS*, the body-prologue instruction opening this body's
   runtime DebugFrame, which the (:frame-set ...) stores then write into. It must
   dominate every store in the method; hence the head of the body, before the TCO
   loop label (one frame per invocation; tail iterations overwrite its variables)
   and outside any branch. A body with no (:frame-enter) simply records no locals:
   the assembler treats (:frame-set ...) as a no-op there.
   FN-NAME is the body's runtime function name, passed to the runtime so it can
   tell whether this invocation pushed a call-stack frame of its own. An
   empty/absent one means the body runs anonymously (lambda / closure), which never
   does: it shares the caller's depth and must not evict the caller's own locals."
  (when *emit-frame-locals*
    `((:frame-enter ,(if (and fn-name (string/= fn-name "")) fn-name nil)))))

(defun emit-box-create (key value-instrs var)
  "Emit IL creating a boxed-variable cell in local slot KEY, initialized to the
   value pushed by VALUE-INSTRS, and naming it for the PDB. Boxed vars (mutated
   AND captured) live in a heap cell so a closure and its enclosing frame share
   the mutation. Normally the cell is a LispObject[1]; under debug info emission
   it is a LispBox class instead, whose Value field the VS Locals window shows
   directly (a LispObject[1] would display as a one-element array). Paired with
   compile-var-ref's box read and compile-setq's box write, which branch on the
   same *emit-source-lines* flag."
  (if *emit-source-lines*
      `((:declare-local ,key "LispBox")
        ,@value-instrs
        (:newobj "LispBox") (:stloc ,key)
        ,@(%local-var-marker key var :box))
      (if (%instrs-need-empty-stack-p value-instrs)
          ;; VALUE-INSTRS leave or enter a protected region (a TAGBODY's
          ;; dispatch loop, a BLOCK with a non-local exit, ...): LEAVE empties
          ;; the evaluation stack, so the array and index cannot sit under it.
          ;; Compute the value into a temporary first.
          (let ((tmp (gen-local "BOXINIT")))
            `((:declare-local ,key "LispObject[]")
              (:declare-local ,tmp "LispObject")
              ,@value-instrs (:stloc ,tmp)
              (:ldloc ,tmp) (:call "Runtime.NewBox") (:stloc ,key)
              ,@(%local-var-marker key var :box)))
          `((:declare-local ,key "LispObject[]")
            ,@value-instrs (:call "Runtime.NewBox") (:stloc ,key)
            ,@(%local-var-marker key var :box)))))

(defun emit-long-box-create (key value-instrs var)
  "Emit IL creating the LongBox cell of a captured, assigned FIXNUM variable in local slot KEY,
   initialized to the fixnum VALUE-INSTRS push (anything else is a type error). The key is
   marked, which is how every later reference to the variable knows the cell is a LongBox."
  (setf (get key 'long-box) t)
  (let ((tmp (gen-local "LBOXINIT")))
    `((:declare-local ,key "LongBox")
      (:declare-local ,tmp "LispObject")
      ,@value-instrs (:stloc ,tmp)
      (:ldloc ,tmp) (:unbox-fixnum) (:newobj "LongBox") (:stloc ,key)
      ,@(%local-var-marker key var :box))))

(defun %instrs-need-empty-stack-p (instrs)
  "True if INSTRS contain a LEAVE or open a protected region, either of which
   requires the evaluation stack to hold nothing of the caller's."
  (some (lambda (ins)
          (and (consp ins)
               (member (car ins) '(:leave :begin-exception-block))))
        instrs))

(defun %synthetic-capture-name-p (name)
  "True if NAME is a compiler-synthesized captured slot, a labels/flet function
   cell (__LABELFN_), a block tag (%BTAG-), or a tagbody id (%TBID-), rather
   than a user variable. Such slots are excluded from the debugger's Locals; only
   real captured variables are named there."
  (flet ((pfx (p) (let ((n (length p)))
                    (and (>= (length name) n) (string= name p :end1 n)))))
    (or (labels-cell-var-p name)
        (pfx "%BTAG-")
        (pfx "%TBID-"))))

(defvar *tail-prefix-max-instrs* 1000
  "Largest body, in SIL instructions, whose calls in tail position are made as
   tail calls. The CLR JIT compiles a method that contains an explicit tail call
   with full optimization on its first call instead of at tier 0, and full
   optimization costs several times as much JIT time per IL byte. For a small
   function that is cheap and the call stays a real tail call. For a large one it
   is paid once, up front, whether or not the function recurses: a test suite or
   a top-level lambda of a few thousand instructions spends most of its first
   call in the JIT. Past this size every call is an ordinary call.")

(defun tail-calls-off-p (body)
  "T when the function compiled from BODY makes no tail calls: (debug 3), from
   its own declaration or else from DECLAIM, as SBCL does, so every caller stays
   in the backtrace."
  (let ((declared (body-declared-debug body)))
    (eql (or declared *optimize-debug*) 3)))

(defun %tail-self-instrs (fn-name body body-instrs &optional anonymous)
  "The (:tail-self NAME) marker that lets the assembler make the calls in tail
   position of this function body tail calls, or NIL for none. The assembler
   finds those calls itself (a call whose value reaches the method's RET through
   nothing but branches and a local it is stored to and loaded back from, outside
   any protected region), so a call inside a special binding, UNWIND-PROTECT,
   HANDLER-CASE or the argument of THROW is never one, and neither is one whose
   value LET binds (that keeps only the first value). NAME is the name of the debugger frame the body runs under when
   called normally (FN-NAME), or NIL for a body that records none of its own: a
   closure (ANONYMOUS), a lambda, or a (debug 0) function. See the tail-call
   section of Function.cs for what the name is used for."
  (unless (or (tail-calls-off-p body)
              (> (length body-instrs) *tail-prefix-max-instrs*))
    `((:tail-self ,(if (or anonymous
                           (null fn-name) (equal fn-name "")
                           (debug-frames-off-p body))
                       nil
                       fn-name)))))

(defun %conditional-arms (form)
  "(test then [else]) for FORM when it is an IF / WHEN / UNLESS, else NIL.
   WHEN and UNLESS are lowered here the same way their handlers lower them."
  (case (car form)
    (if (when (<= 3 (length form) 4) (cdr form)))
    (when (when (>= (length form) 2)
            (list (cadr form) (cons 'progn (cddr form)))))
    (unless (when (>= (length form) 2)
              (list (cadr form) nil (cons 'progn (cddr form)))))))

(defun %cond-for-effect (clauses)
  "The COND with clauses CLAUSES as nested IFs, for a body whose value is discarded; NIL when
   a clause is not a list with a body (a test-only clause yields its test value, which the
   ordinary COND path keeps) or the list is not proper."
  (and (listp clauses)
       (null (cdr (last clauses)))
       (every (lambda (c) (and (consp c) (consp (cdr c)) (null (cdr (last c))))) clauses)
       (labels ((build (cs)
                  (cond ((null cs) nil)
                        ((eq (caar cs) t) `(progn ,@(cdar cs)))
                        (t (let ((rest (build (cdr cs))))
                             (if (cdr cs)
                                 `(if ,(caar cs) (progn ,@(cdar cs)) ,rest)
                                 `(if ,(caar cs) (progn ,@(cdar cs)))))))))
         (or (build clauses) (and (null clauses) '(progn))))))

(defun compile-and-pop (form)
  "Compile FORM for effect. Uses void call variants when available to avoid allocation.
   Returns CIL instructions without (:pop) if a void variant was used."
  (when (and *xref-caller* (not *at-toplevel*)) (xref-walk form))
  (let ((prefix (%form-prefix-code form)))
    (when prefix
      (return-from compile-and-pop
        (let ((*form-prefixed* form)) (append prefix (compile-and-pop form))))))
  (let ((op (and (consp form) (symbolp (car form)) (car form)))
        (inline-body nil))
    (cond
      ;; Direct vector-push-extend in for-effect position: use void variant (no Fixnum.Make)
      ((and (eq op 'vector-push-extend) (= (length (cdr form)) 2))
       (compile-binary-call (cdr form) "Runtime.VectorPushExtendVoid2"))
      ;; (INCF (ACCESSOR X)) / (DECF ...) whose expansion is the structure-slot primitive: compile the
      ;; expansion, so the discarded value reaches the void entry below.
      ((and (member op '(incf decf))
            (not *at-toplevel*)
            (not (local-function-entry op))
            (not (macrolet-shadowed-p op))
            (find-macro-expander op)
            (let ((expanded (%macroexpand-for-compile form (find-macro-expander op))))
              (and (consp expanded) (member (car expanded) '(%struct-incf %struct-decf))
                   (progn (setf op expanded) t))))
       ;; The object and the delta are plain variables (that is when the expansion has no
       ;; temporaries): the same update as an ordinary SETF of the slot, which the typed slot
       ;; paths compile to a raw read, add and store.
       (let ((place (cadr form)) (delta (if (cddr form) (caddr form) 1)))
         (if (and (consp place) (symbolp (car place)))
             (compile-and-pop `(setf ,place (,(if (eq (car form) 'incf) '+ '-) ,place ,delta)))
             (compile-and-pop op))))
      ;; INCF / DECF of a FIXNUM structure slot, its value discarded: the void entry, which does not
      ;; box the new value.
      ((and (member op '(%struct-incf %struct-decf)) (= (length (cdr form)) 5))
       (destructuring-bind (obj idx delta type info) (cdr form)
         (flet ((unq (q) (if (and (consp q) (eq (car q) 'quote)) (cadr q) q)))
           `(,@(let ((*in-tail-position* nil) (*in-mv-context* nil))
                 `(,@(compile-value-arg obj)
                   ,@(compile-value-arg idx)
                   ,@(compile-value-arg delta)))
             ,@(compile-quoted (unq type))
             ,@(compile-quoted (unq info))
             (:call ,(if (eq op '%struct-incf) "Runtime.StructIncfVoid" "Runtime.StructDecfVoid"))))))
      ;; (FUNCALL #'(SETF F) ...) storing a word of adjacent octets, its value
      ;; discarded: the wide store only.
      ((and (eq op 'funcall) (not *at-toplevel*) (octet-word-store-info form))
       (compile-octet-word-store (octet-word-store-info form) nil))
      ;; A conditional whose value is discarded compiles its arms for effect too.
      ;; Otherwise both arms must leave a value at the branch merge, and an arm
      ;; that assigns to a native-slot variable boxes it to do so -- for a value
      ;; nobody reads. (SETQ inside a WHEN in a loop body is the shape where this
      ;; costs the most: one box an iteration.)
      ((and op (member op '(if when unless))
            (not (macrolet-shadowed-p op))
            (not (local-function-entry op))
            (%conditional-arms form))
       (compile-if (%conditional-arms form) t))
      ;; A COND whose value is discarded is the same chain of IFs for effect: otherwise the last
      ;; form of a clause is compiled for its value (a boxed (INCF I)) that nobody reads.
      ((and (eq op 'cond)
            (not (macrolet-shadowed-p op))
            (not (local-function-entry op))
            (%cond-for-effect (cdr form)))
       (compile-and-pop (%cond-for-effect (cdr form))))
      ;; A MACROLET / SYMBOL-MACROLET whose value is discarded discards its body's value.
      ((and (member op '(macrolet symbol-macrolet))
            (not *at-toplevel*)
            (not (macrolet-shadowed-p op))
            (not (local-function-entry op))
            (consp (cdr form)) (listp (cadr form)))
       (if (eq op 'macrolet)
           (compile-macrolet (cadr form) (cddr form) #'%compile-discarded-body)
           (compile-symbol-macrolet (cadr form) (cddr form) #'%compile-discarded-body)))
      ;; Every form of a discarded PROGN is discarded, the last one included.
      ;; Without this the arms above stop here, since WHEN's body arrives wrapped
      ;; in one.
      ((and (eq op 'progn)
            (not (macrolet-shadowed-p op))
            (not (local-function-entry op)))
       (loop for sub in (cdr form) append (compile-and-pop sub)))
      ((and (eq op '%aref-set) (%aref-copy-plan form))
       (compile-aref-copy (%aref-copy-plan form)))
      ((and (eq op '%aref-set) (%aref-set-long-plan form))
       (compile-aref-set-long (%aref-set-long-plan form)))
      ;; A SETF whose value is discarded: its expansion is discarded, so the
      ;; LET* and the substituted INLINE (SETF F) body it is made of are too.
      ;; The new value the body returns would otherwise be boxed for nobody.
      ((and (eq op 'setf)
            (not *at-toplevel*)
            (not (local-function-entry op))
            (find-macro-expander op))
       (let ((expanded (%macroexpand-for-compile form (find-macro-expander op))))
         (if (%discard-transparent-form-p expanded)
             `(,@(%source-line-marker form) ,@(compile-and-pop expanded))
             `(,@(compile-expr form) (:pop)))))
      ;; A CASE / ECASE / TYPECASE / ETYPECASE whose value is discarded: its expansion (a LET around a COND) is discarded as a whole, so the last
      ;; form of a clause (an (INCF N) that nobody reads) is not boxed.
      ((and (member op '(case ecase typecase etypecase))
            (not *at-toplevel*)
            (not (local-function-entry op))
            (not (macrolet-shadowed-p op))
            (find-macro-expander op))
       (let ((expanded (%macroexpand-for-compile form (find-macro-expander op))))
         (if (%discard-transparent-form-p expanded)
             `(,@(%source-line-marker form) ,@(compile-and-pop expanded))
             `(,@(compile-expr form) (:pop)))))
      ;; A LET / LET* whose value is discarded discards its last form too.
      ;; Not with a SPECIAL binding: that body runs inside a try/finally whose
      ;; shape expects the value.
      ((and (member op '(let let*))
            (not *at-toplevel*)
            (consp (cdr form)) (listp (cadr form))
            (%boolean-branchable-let-p (cadr form) (cddr form)))
       (compile-let (cadr form) (cddr form) (eq op 'let*)
                    #'%compile-discarded-body))
      ;; A BLOCK nothing visibly returns from, its value discarded: the body is
      ;; compiled as statements without the block's result slot, the same
      ;; transparent treatment a test position gives it.
      ((and (eq op 'block)
            (not *at-toplevel*)
            (consp (cdr form)) (symbolp (cadr form)) (cddr form))
       (%compile-discarded-block form))
      ;; A call substituted by an INLINE proclamation, its value discarded: the
      ;; expansion (a LET around the BLOCK) is discarded as a whole.
      ((and (not *at-toplevel*) (%discard-inline-expansion form))
       (let ((*at-toplevel* nil))
         (compile-and-pop (%discard-inline-expansion form))))
      ;; A call of a local function whose body is substituted at the call site, its value discarded: the
      ;; substituted body is discarded as a whole, so its last form (an (INCF I) that nobody reads) is not boxed.
      ((and (not *at-toplevel*) op (symbolp op)
            (not (special-operator-name-p op))
            (local-function-entry op)
            (not (%lexical-macro-p op))
            (setq inline-body (maybe-expand-local-inline op form)))
       (let ((*inlining-stack* (cons op *inlining-stack*)))
         (compile-and-pop inline-body)))
      (t `(,@(compile-expr form) (:pop))))))

(defun %source-line-marker (form)
  "The source-span marker COMPILE-EXPR puts in front of FORM's code, as a list
   of zero or one instruction."
  (when (and *emit-source-lines* (consp form))
    (let ((span (funcall *emit-source-lines* form)))
      (when span (list (cons :line span))))))

(defun %discard-inline-expansion (form)
  "The INLINE expansion of FORM when FORM is a call the compiler would
   substitute: (F args...) for a function F, or (FUNCALL #'(SETF F) args...).
   NIL otherwise, including whenever something else would claim the call
   first (a handler, a macro, a compiler macro, a local function)."
  (when (consp form)
    (let ((op (car form)))
      (cond
        ((and (eq op 'funcall)
              (not (local-function-entry op))
              (consp (cdr form))
              (let ((fe (cadr form)))
                (and (consp fe) (eq (car fe) 'function)
                     (consp (cdr fe)) (null (cddr fe))
                     (%setf-function-name-p (cadr fe)))))
         (let ((name (cadr (cadr form))))
           (maybe-expand-inline name (cons name (cddr form)))))
        ((and (symbolp op) op
              (not (special-operator-name-p op))
              (not (gethash op *compile-form-handlers*))
              (not (local-function-entry op))
              (not (macrolet-shadowed-p op))
              (not (find-macro-expander op))
              (gethash op *inline-defs*)
              (not (and *labels-demoted* (assoc op *labels-demoted* :test #'eq)))
              (not (maybe-expand-compiler-macro op form)))
         (maybe-expand-inline op form))))))

(defun %discard-transparent-form-p (form)
  "True when COMPILE-AND-POP compiles FORM differently from its value: a form
   whose value it never builds."
  (and (consp form)
       (or (member (car form) '(let let* block progn))
           (and (%discard-inline-expansion form) t)
           (and (eq (car form) '%aref-set)
                (or (%aref-copy-plan form) (%aref-set-long-plan form))
                t))))

(defun %aref-copy-plan (form)
  "For FORM = (%AREF-SET DST D... (AREF SRC S...)), its value discarded, with
   rank 1 or 2 on each side, every subscript lowered to an int64, and the
   element storage of one side not known here (the other's unknown or integer;
   a known integer SRC only when read without a hoisted buffer):
   (DST D-SUBSCRIPTS SRC S-SUBSCRIPTS).
   Such a store would box the element only to unbox it again."
  (let* ((args (cdr form))
         (val (car (last args)))
         (didx (butlast (cdr args))))
    (and (consp val) (eq (car val) 'aref)
         (not (local-function-entry 'aref))
         (not (macrolet-shadowed-p 'aref))
         (not (local-function-entry '%aref-set))
         (<= 1 (length didx) 2)
         (<= 1 (length (cddr val)) 2)
         (every #'fixnum-long-lowerable-p didx)
         (every #'fixnum-long-lowerable-p (cddr val))
         (let ((dst-known (numeric-array-aref-entry `(aref ,(car args) ,@didx)))
               (src-known (numeric-array-aref-entry val)))
           (if dst-known
               (and (not src-known) (numeric-array-aref-info `(aref ,(car args) ,@didx)))
               (or (not src-known)
                   (and (numeric-array-aref-info val)
                        (not (array-backing-entry-for-read val))))))
         (list (car args) didx (cadr val) (cddr val)))))

(defun compile-aref-copy (plan)
  "The element move of an %AREF-COPY-PLAN, as a void Runtime.ArefCopy<D><S>L
   call. Arrays and subscripts are evaluated in source order."
  (destructuring-bind (dst didx src sidx) plan
    (let* ((method (format nil "Runtime.ArefCopy~D~DL" (length didx) (length sidx)))
           (parts (append (list (cons dst nil))
                          (mapcar (lambda (i) (cons i t)) didx)
                          (list (cons src nil))
                          (mapcar (lambda (i) (cons i t)) sidx))))
      (flet ((emit (part)
               (if (cdr part)
                   (compile-expr-to-long (car part))
                   (let ((*in-tail-position* nil) (*in-mv-context* nil))
                     (compile-expr (car part))))))
        (if (every (lambda (p) (simple-expr-p (car p))) parts)
            `(,@(loop for p in parts append (emit p))
              (:call ,method))
            (let ((tmps (mapcar (lambda (p) (gen-local (if (cdr p) "ACI" "ACA"))) parts)))
              `(,@(loop for p in parts for tk in tmps
                        collect `(:declare-local ,tk ,(if (cdr p) "Int64" "LispObject")))
                ,@(loop for p in parts for tk in tmps
                        append `(,@(emit p) (:stloc ,tk)))
                ,@(mapcar (lambda (tk) `(:ldloc ,tk)) tmps)
                (:call ,method))))))))

(defun %aref-set-long-plan (form)
  "For FORM = (%AREF-SET DST D... X), its value discarded, DST of rank 1 or 2
   with its element storage not known here, every subscript lowered to an
   int64, and X an element of an array whose integer storage is known here:
   (DST D-SUBSCRIPTS X). X is stored without being boxed when DST can hold it."
  (let* ((args (cdr form))
         (val (car (last args)))
         (didx (butlast (cdr args))))
    (and (not (local-function-entry '%aref-set))
         (<= 1 (length didx) 2)
         (every #'fixnum-long-lowerable-p didx)
         (not (numeric-array-aref-entry `(aref ,(car args) ,@didx)))
         (numeric-array-aref-info val)
         (list (car args) didx val))))

(defun compile-aref-set-long (plan)
  "The store of an %AREF-SET-LONG-PLAN, as a void Runtime.ArefSetLong<D>L call.
   The array, the subscripts and the value are evaluated in source order."
  (destructuring-bind (dst didx val) plan
    (let ((a-tmp (gen-local "ASA"))
          (i-tmps (mapcar (lambda (i) (declare (ignore i)) (gen-local "ASI")) didx))
          (v-tmp (gen-local "ASV")))
      `((:declare-local ,a-tmp "LispObject")
        ,@(mapcar (lambda (tk) `(:declare-local ,tk "Int64")) i-tmps)
        (:declare-local ,v-tmp "Int64")
        ,@(let ((*in-tail-position* nil) (*in-mv-context* nil))
            (compile-expr dst))
        (:stloc ,a-tmp)
        ,@(loop for i in didx for tk in i-tmps
                append `(,@(compile-expr-to-long i) (:stloc ,tk)))
        ,@(let ((*in-tail-position* nil) (*in-mv-context* nil))
            (compile-as-long val))
        (:stloc ,v-tmp)
        (:ldloc ,a-tmp)
        ,@(mapcar (lambda (tk) `(:ldloc ,tk)) i-tmps)
        (:ldloc ,v-tmp)
        (:call ,(format nil "Runtime.ArefSetLong~DL" (length didx)))))))

;;; Statements and the multiple-values channel.
;;;
;;; A body's forms before the last are compiled for effect, and the channel
;;; (MultipleValues) was reset after each of them, so that values one of them
;;; published cannot be read by the next one or by whoever reads the body's
;;; values. A statement that cannot touch the channel at all (raw arithmetic,
;;; an array or slot store) needs no reset after it: the channel is then what
;;; it was before the statement, and dropping such statements from the body
;;; would leave the same channel for the forms after them. The reset is placed
;;; once, before the first form after a statement that can touch the channel.

(defun %mv-neutral-call-p (method)
  "True for a method a statement may call and still leave the multiple-values
   channel untouched: none of these runs Lisp code that can return normally,
   and none publishes values. MultipleValues.Reset only empties the channel."
  (member method
          '("Fixnum.Make" "MultipleValues.Reset" "MultipleValues.ResetOnExit"
            ;; Element reads of arrays and reads of special variables return what was stored.
            "Runtime.ArefL" "Runtime.Aref2DL" "Runtime.Aref3DL" "Runtime.Aref" "Runtime.Aref2D" "Runtime.Aref3D"
            "DynamicBindings.GetLazy" "DynamicBindings.Get"
            "Runtime.ArefNumL" "Runtime.ArefSetNumL"
            "Runtime.ArefNumLCold" "Runtime.ArefSetNumLCold" "Runtime.ArefNum2DLCold"
            "Runtime.ArefSetNum2DLCold" "Runtime.ArefNum3DLCold" "Runtime.ArefSetNum3DLCold"
            "Runtime.BoxU64" "Runtime.ShlU64" "Runtime.ShrU64"
            "Runtime.RotateLeft32" "Runtime.RotateLeft64"
            "Runtime.BackingU64" "Runtime.ArefU64Bits" "Runtime.ArefSetU64Bits"
            "Runtime.CheckStoreU8" "Runtime.CheckStoreU16" "Runtime.CheckStoreI32"
            "Runtime.CheckStoreUnsigned" "Runtime.CheckStoreSigned"
            "Runtime.StructRefL" "Runtime.StructSetL" "Runtime.StructOf"
            "Runtime.StructRefLK" "Runtime.StructRefLKT" "Runtime.StructSetLK"
            "Runtime.RawInlineAt" "Runtime.RawInlineSet"
            "Runtime.StructOfMasked"
            "Runtime.ReadU16LE" "Runtime.ReadU16BE" "Runtime.ReadU32LE"
            "Runtime.ReadU32BE" "Runtime.ReadU64LE" "Runtime.ReadU64BE"
            "Runtime.WriteU16LE" "Runtime.WriteU16BE" "Runtime.WriteU32LE"
            "Runtime.WriteU32BE" "Runtime.WriteU64LE" "Runtime.WriteU64BE"
            "FloatLane.AddD" "FloatLane.SubtractD"
            "FloatLane.MultiplyD" "FloatLane.DivideD"
            "FloatLane.AddS" "FloatLane.SubtractS"
            "FloatLane.MultiplyS" "FloatLane.DivideS"
            "FloatLane.NarrowD" "FloatLane.SinhD"
            "FloatLane.CoshD" "Runtime.ExpDouble" "FloatLane.NonFiniteD" "FloatLane.NonFiniteS" "FloatLane.SinD" "FloatLane.CosD" "FloatLane.TanD" "FloatLane.LogD")
          :test #'equal))

(defun %mv-neutral-op-p (op)
  (or (member op '(:declare-local :label :pop :dup :nop :castclass :load-sym-pkg :load-sym
                   :add :sub :mul :div :rem :div-un :rem-un :neg :not
                   :and :or :xor :shl :shr :shr-un
                   :ceq :clt :cgt :clt-un :cgt-un
                   :leave :go-local :unbox-fixnum :load-const :ldnull))
      (let ((name (symbol-name op)))
        (or (and (>= (length name) 2)
                 (member (subseq name 0 2) '("LD" "ST") :test #'string=)
                 (not (member op '(:ldftn :ldvirtftn))))
            (and (>= (length name) 4) (string= (subseq name 0 4) "CONV"))
            (member op '(:br :brtrue :brfalse :beq :bne-un :blt :ble :bgt :bge
                         :blt-un :ble-un :bgt-un :bge-un))))))

(defun %mv-neutral-instrs-p (instrs)
  "True when INSTRS, a statement compiled for effect, can neither publish
   values to the multiple-values channel nor read it. Runtime.UnwrapMv
   publishes only when handed an MvReturn, so it is allowed right after an
   instruction whose result is never one: a fixnum just boxed, a static field,
   or another unwrap."
  (let ((prev nil))
    (dolist (ins instrs t)
      (unless (and (consp ins)
                   (let ((op (car ins)))
                     (cond ((not (eq op :call)) (%mv-neutral-op-p op))
                           ((equal (second ins) "Runtime.UnwrapMv")
                            (and (consp prev)
                                 (or (eq (car prev) :ldsfld)
                                     (and (eq (car prev) :call)
                                          (member (second prev)
                                                  '("Fixnum.Make" "Runtime.BoxU64" "Runtime.UnwrapMv")
                                                  :test #'equal)))))
                           (t (%mv-neutral-call-p (second ins))))))
        (return nil))
      (setq prev ins))))

(defun %join-statements (compiled)
  "The instructions of statements, each compiled for effect, in order, with
   MultipleValues.Reset where the channel has to be emptied: before every
   statement that can touch the channel and before the form that follows them
   all, whenever a statement since the last reset may have published values.
   COMPILED is a list of (INSTRS . NEUTRAL-P); NEUTRAL-P :DEFAULT asks
   %MV-NEUTRAL-INSTRS-P."
  (let ((neutral (mapcar (lambda (entry)
                           (if (eq (cdr entry) :default)
                               (%mv-neutral-instrs-p (car entry))
                               (cdr entry)))
                         compiled))
        (dirty nil))
    (loop for (entry . rest) on compiled
          for (n . next) on neutral
          append (car entry)
          do (unless n (setq dirty t))
          when (and dirty (or (null rest) (not (car next))))
            append (progn (setq dirty nil)
                          (list (list :call "MultipleValues.Reset"))))))

(defun %compile-statements (forms)
  "FORMS compiled for effect and joined by %JOIN-STATEMENTS, for a body whose
   last form follows them."
  (%join-statements (mapcar (lambda (f) (cons (compile-and-pop f) :default)) forms)))

;;; ============================================================
;;; Named function call (user-defined)
;;; ============================================================

(defun compile-direct-call-args (args)
  "Pre-evaluate args to individual temp locals (not array).
   Returns (temps . eval-instrs) where temps is list of local names.
   Args are never in tail position and receive a single value each."
  (let ((temps (loop for a in args collect (gen-local "DA"))))
    (cons temps
          (loop for arg in args
                for tmp in temps
                append `((:declare-local ,tmp "LispObject")
                         ,@(let ((*in-tail-position* nil)
                                 (*in-mv-context* nil))
                             (compile-expr arg)) (:stloc ,tmp))))))

(defun compile-direct-call-args-long (args)
  "Like compile-direct-call-args but evaluates each arg via compile-as-long -> Int64.
   Used in native function bodies for TCO self-call argument evaluation."
  (let ((temps (loop for a in args collect (gen-local "DA"))))
    (cons temps
          (loop for arg in args
                for tmp in temps
                append `((:declare-local ,tmp "Int64")
                         ,@(let ((*in-tail-position* nil)
                                 (*in-mv-context* nil))
                             (compile-as-long arg))
                         (:stloc ,tmp))))))

;;; (FORMAT dest "literal ~A ~S ~D ~% ~~" args...) with a literal control string made only of
;;; literal text and the parameterless ~A ~S ~D ~% ~~ directives is written as the stream calls it
;;; means: the control string is not parsed again at each call, and no argument vector is built.
;;; Anything else (other directives, parameters or modifiers, a count of arguments that does not
;;; match) is left to the FORMAT function. So is a destination of NIL: it has to build a string
;;; stream first, which costs more than the FORMAT function's own buffer.
(defun %format-simple-parts (control nargs)
  "The parts of the control string CONTROL: strings, :A :S :D (one argument each) and :NL; or
   :DECLINE when it is not made of those or does not take NARGS arguments."
  (let ((parts '()) (lit (make-string-output-stream)) (n 0) (i 0) (len (length control)) (args 0))
    (flet ((flush () (let ((s (get-output-stream-string lit)))
                       (when (plusp (length s)) (push s parts)))))
      (loop while (< i len)
            do (let ((c (char control i)))
                 (cond ((char/= c #\~) (write-char c lit) (incf i))
                       ((>= (1+ i) len) (return-from %format-simple-parts :decline))
                       (t (let ((d (char control (1+ i))))
                            (cond ((char= d #\~) (write-char #\~ lit))
                                  ((char= d #\%) (flush) (push :nl parts))
                                  ((char= d #\&) (flush) (push :amp parts))
                                  ((char-equal d #\a) (flush) (push :a parts) (incf args))
                                  ((char-equal d #\s) (flush) (push :s parts) (incf args))
                                  ((char-equal d #\d) (flush) (push :d parts) (incf args))
                                  ((char-equal d #\x) (flush) (push :x parts) (incf args))
                                  ((char-equal d #\b) (flush) (push :b parts) (incf args))
                                  ((char-equal d #\c) (flush) (push :c parts) (incf args))
                                  (t (return-from %format-simple-parts :decline)))
                            (incf i 2))))))
      (setq n args)
      (flush))
    (if (= n nargs) (nreverse parts) :decline)))

(defun %format-simple-form (args)
  "The form that writes (FORMAT . ARGS) directly, or NIL to leave the call alone."
  (when (and (consp args) (consp (cdr args)) (stringp (cadr args)))
    (let* ((dest (car args)) (control (cadr args)) (vals (cddr args))
           (parts (%format-simple-parts control (length vals))))
      (unless (eq parts :decline)
        (let* ((temps (mapcar (lambda (v) (declare (ignore v)) (gensym "FA")) vals))
               (sv (gensym "FS"))
               (dv (gensym "FD"))
               (writes (let ((ts temps))
                         (mapcar (lambda (p)
                                   (cond ((stringp p) `(write-string ,p ,sv))
                                         ((eq p :nl) `(terpri ,sv))
                                         ((eq p :amp) `(fresh-line ,sv))
                                         (t (let ((tmp (pop ts)))
                                              (ecase p
                                                (:a `(princ ,tmp ,sv))
                                                (:s `(prin1 ,tmp ,sv))
                                                (:d `(%format-d ,tmp ,sv))
                                                (:x `(%format-x ,tmp ,sv))
                                                (:b `(%format-b ,tmp ,sv))
                                                (:c `(write-char ,tmp ,sv)))))))
                                 parts)))
               (val-bindings (mapcar #'list temps vals)))
          (cond ((eq dest t)
                 `(let* ,val-bindings
                    (let ((,sv *standard-output*))
                      ,@writes
                      nil)))
                ((null dest)
                 (let ((n (length temps)))
                   (if (<= n 4)
                       `(let* ,val-bindings
                          (,(intern (format nil "%FORMAT-NIL-~D" n) "DOTCL-INTERNAL")
                           ,control ,@temps))
                       `(let* ,val-bindings
                          (funcall 'format nil ,control ,@temps)))))
                (t
                 `(let* ((,dv ,dest) ,@val-bindings)
                    (if (streamp ,dv)
                        (let ((,sv ,dv))
                          ,@writes
                          nil)
                        (funcall 'format ,dv ,control ,@temps))))))))))

;; The structure may be redefined later, so a call built here must not be the one that
;; reports a slot type the new definition no longer has. A value for a typed slot is
;; accepted only when it is statically of the slot's type (the check is then empty);
;; any other typed slot leaves the call to the constructor itself.
(defun %boa-args-need-no-check-p (entry args)
  (let ((slots (fourth entry)))
    (loop for kw in (fifth entry)
          for a in args
          always (let* ((slot (find kw slots
                                    :key (lambda (s) (intern (symbol-name (car s)) "KEYWORD"))))
                        (ty (and slot (getf (cddr slot) :type))))
                   (or (null ty) (eq ty t)
                       (and (eq ty 'double-float) (double-float-typed-p a))
                       (and (eq ty 'single-float) (single-float-typed-p a))
                       (and (eq ty 'fixnum) (fixnum-typed-p a)))))))

(defun %boa-guarded-form (name entry args)
  "For a BOA constructor call whose typed fixnum / double-float / single-float slots receive values not known
   statically to be of their type: the values go to temporaries in the order written, and when every one of them
   is of its slot's type the call is built where it stands (each value then known to be of its type, so the raw
   slots are written unboxed); otherwise the constructor is called as it was, so a wrong value is reported by the
   constructor as always, and a structure redefined since this call was compiled is reported by it too. Else NIL."
  (let ((slots (fourth entry)))
    (when (and slots (every #'consp slots)
               (loop for kw in (fifth entry)
                     always (let* ((slot (find kw slots :key (lambda (s) (intern (symbol-name (car s)) "KEYWORD"))))
                                   (ty (and slot (getf (cddr slot) :type))))
                              (or (null ty) (eq ty t) (member ty '(fixnum double-float single-float))))))
      (let* ((temps (loop for a in args collect (gensym "BA")))
             (tests (loop for kw in (fifth entry) for a in args for tmp in temps
                          for ty = (let ((slot (find kw slots :key (lambda (s) (intern (symbol-name (car s)) "KEYWORD")))))
                                     (and slot (getf (cddr slot) :type)))
                          when (and (member ty '(fixnum double-float single-float))
                                    (not (case ty
                                           (double-float (double-float-typed-p a))
                                           (single-float (single-float-typed-p a))
                                           (fixnum (fixnum-typed-p a)))))
                            collect `(typep ,tmp ',ty)))
             (typed-args (loop for kw in (fifth entry) for tmp in temps
                               for ty = (let ((slot (find kw slots :key (lambda (s) (intern (symbol-name (car s)) "KEYWORD")))))
                                          (and slot (getf (cddr slot) :type)))
                               collect (if (member ty '(fixnum double-float single-float)) `(the ,ty ,tmp) tmp)))
             (direct (%struct-ctor-direct-form
                      (subseq entry 0 4)
                      (loop for k in (fifth entry) for a in typed-args append (list k a)))))
        (when (and direct tests)
          `(let* ,(loop for tmp in temps for a in args collect (list tmp a))
             (if (and ,@tests)
                 ,direct
                 (locally (declare (notinline ,name)) (,name ,@temps)))))))))

(defun %struct-ctor-key-args (keywords args)
  "ARGS parsed as a keyword argument list for KEYWORDS: an alist of
   (KEYWORD . VALUE-FORM) in the order written, or :DECLINE when the call is not
   statically resolvable; an odd or dotted argument list, a key that is not a
   literal keyword or not a slot of this structure, or a key given twice (CLHS
   says the leftmost wins, but every value form is still evaluated, so a rewrite
   would have to keep the discarded ones)."
  (let ((rest args) (supplied '()) (ok t))
    (loop while (and ok rest)
          do (let ((k (car rest)))
               (if (and (consp (cdr rest))
                        (keywordp k)
                        (member k keywords)
                        (not (assoc k supplied)))
                   (progn (push (cons k (cadr rest)) supplied)
                          (setf rest (cddr rest)))
                   (setf ok nil))))
    (if ok (nreverse supplied) :decline)))

(defun %slot-type-in-int64-p (ty &optional (depth 0))
  "True when every value of the slot type TY is an integer of the int64 range, so a value that passed
   its slot check can be taken as a fixnum: FIXNUM, an INTEGER range or (UNSIGNED-BYTE N) within int64,
   or a DEFTYPE that expands to one."
  (and ty (< depth 8)
       (or (eq ty 'fixnum)
           (and (%typep-int64-range ty) t)
           (and (symbolp ty)
                *known-type-name-p-fn* *typexpand-1-fn*
                (eq (funcall *known-type-name-p-fn* ty) :deftype)
                (null (find-class ty nil))
                (multiple-value-bind (e expanded)
                    (handler-case (funcall *typexpand-1-fn* ty) (error () (values nil nil)))
                  (and expanded (not (eq e ty)) (%slot-type-in-int64-p e (1+ depth))))))))

(defun %ctor-special-read-init-p (init)
  "True when INIT is a read of a globally special variable the constructor and its call site see alike:
   no symbol macro of that name is in scope here. The value is the one the constructor would read."
  (and init (symbolp init) (not (keywordp init)) (not (eq init t))
       (or (gethash init *global-specials*) (%runtime-special-p init))
       (not (nth-value 1 (lookup-symbol-macro init)))))

(defun %struct-ctor-direct-form (entry args)
  "The form a keyword-constructor call rewrites to, or NIL to leave the call alone.
   ENTRY is a *STRUCT-KEYWORD-CTORS* value: (STRUCT-NAME KEYWORDS INITFORMS).

   An omitted slot contributes its initform, so it is only usable when that form
   is constant: the constructor evaluates initforms in its own scope, and moving a
   non-constant one to the call site would evaluate it in the caller's instead.

   Argument forms are evaluated left to right as written (CLHS 3.1.2.1.2.3). When
   the keywords are written in slot order the rewrite preserves that by itself;
   otherwise the values are bound to temporaries in the order written first."
  (let* ((struct-name (first entry))
         (keywords (second entry))
         (initforms (third entry))
         (supplied (%struct-ctor-key-args keywords args)))
    (unless (eq supplied :decline)
      (let ((written (mapcar #'car supplied))
            (usable t))
        (loop for k in keywords
              for init in initforms
              do (unless (or (assoc k supplied) (constantp init) (%ctor-special-read-init-p init))
                   (setf usable nil)))
        (when usable
          (let* ((slots (fourth entry))
                 ;; The constructor's own DEFUN checks every initial value
                 ;; against the slot's declared :TYPE. Rewriting the call has to
                 ;; carry those checks along, or the SAME call means one thing
                 ;; interpreted (which calls the DEFUN) and another compiled.
                 ;;
                 ;; Not emitted under (safety 0): the check would compile away
                 ;; there anyway, and asking here as well keeps the fast shape
                 ;; -- and the temporaries it does not need -- byte for byte
                 ;; what it was.
                 (checked (and slots
                               (not (compiling-at-safety-0-p))
                               (some (lambda (s) (getf (cddr s) :type)) slots)))
                 ;; An omitted slot whose initform reads a global special is read after the supplied
                 ;; values are evaluated, as the constructor does: they go through temporaries first.
                 (special-inits (loop for k in keywords
                                      for init in initforms
                                      thereis (and (not (assoc k supplied)) (not (constantp init)))))
                 (reordered (not (equal written
                                        (remove-if-not (lambda (k) (member k written))
                                                       keywords))))
                 ;; A checked value is read twice (once by the check, once by
                 ;; the store), so it goes through a temporary whatever the
                 ;; keyword order was. The bindings are in the order the
                 ;; arguments were written, which is the order they must be
                 ;; evaluated in; the checks then run in slot order, as they do
                 ;; inside the DEFUN.
                 (temps (when (or reordered checked special-inits)
                          (loop for s in supplied
                                collect (cons (car s) (gensym "SV")))))
                 (values (loop for k in keywords
                               for init in initforms
                               collect (let ((cell (assoc k supplied)))
                                         (cond ((null cell) init)
                                               (temps (cdr (assoc k temps)))
                                               (t (cdr cell))))))
                 (kind (fifth entry))
                 ;; A value that passed its slot check is known to be of the slot's type. Saying so lets a
                 ;; slot stored raw take the value unboxed (the raw plan of %MAKE-STRUCT) instead of going through
                 ;; the boxed constructor, which checks every raw slot again and costs twice the allocation.
                 ;; Only the call gets these; the checks above still test the plain temporaries.
                 (call-values (if checked
                                  (loop for v in values
                                        for s in slots
                                        collect (let ((ty (getf (cddr s) :type)))
                                                  (cond ((not (and (symbolp v) (rassoc v temps))) v)
                                                        ((member ty '(double-float single-float)) `(the ,ty ,v))
                                                        ((%slot-type-in-int64-p ty)
                                                         `(the fixnum ,v))
                                                        (t v))))
                                  values))
                 (call (if kind
                           ;; A (:TYPE VECTOR) / (:TYPE LIST) structure: the elements its
                           ;; constructor builds, with this call's values in the slot positions.
                           `(,(if (eq kind :list) 'list 'vector)
                             ,@(mapcar (lambda (e)
                                         (cond ((null e) nil)
                                               ((eq (car e) :quote) (list 'quote (cadr e)))
                                               ((eq (car e) :s) (nth (cadr e) values))))
                                       (sixth entry)))
                           `(%make-struct ',struct-name ,@call-values)))
                 (body (if checked
                           `(progn
                              ,@(remove nil
                                        (loop for s in slots
                                              for v in values
                                              collect (%slot-check-stmt v s struct-name)))
                              ,call)
                           call)))
            (if temps
                `(let* ,(loop for s in supplied
                              collect (list (cdr (assoc (car s) temps)) (cdr s)))
                   ,body)
                body)))))))

;; Value modes a call can pass (MultipleValues.ModePrimary / ModeCapture).
(defparameter +mv-mode-primary+ 1)
(defparameter +mv-mode-capture+ 2)

(defun %call-site-mv-mode (args &optional name self-call-p)
  "Instructions that push the value mode for a call whose argument forms are
   ARGS, or NIL for a plain call. The result is consumed at once when the call
   is the form of *MV-EXPECT-ARGS*: as its primary value (for a global callee
   only when it is known to take a mode, see *MV-TAIL-FUNCTIONS*) or captured
   into the thread state. A call in the tail of a body that took a mode passes that mode on,
   since its values are that body's own."
  (let ((ex *mv-expect-args*))
    (cond ((not *mv-mode-elision*) nil)
          ((and ex (eq (car ex) args))
           ;; This call's result is consumed right here; it is not the body's
           ;; return value even where *IN-TAIL-POSITION* is still set (an
           ;; argument compiled by COMPILE-FOR-SINGLE-VALUE).
           (case (cdr ex)
             (:primary
              ;; A body's call to itself: whether it takes a mode is not known
              ;; until it is compiled, and the callee decides anyway.
              (when (or self-call-p
                        ;; A local function or a FUNCALL: no name to look up,
                        ;; and the callee decides anyway.
                        (null name)
                        (%mv-tail-function-p name))
                `((:ldc-i4 ,+mv-mode-primary+))))
             (:capture
              (when *in-mv-context*
                `((:ldc-i4 ,+mv-mode-capture+))))))
          ((and *in-tail-position* (%mv-mode-local))
           (%mv-mode-push))
          (t nil))))

(defun %compile-for-capture (form)
  "FORM compiled for a consumer that reads its values out of the thread state
   the moment it returns (CAPTUREFORBIND, NTH-VALUE). MV
   context keeps the values; no tail position, so a self-call in FORM is not
   turned into a loop. With value modes on, FORM's own tail answers the capture
   mode: a (VALUES ...) there, or a call there, puts the values where the
   consumer reads them without an MvReturn, as at the tail of a body whose
   caller asked for a capture."
  (let ((*in-mv-context* t)
        ;; A named call written directly here is consumed the moment it returns.
        (*mv-expect-args* (if (consp form) (cons (cdr form) :capture) nil)))
    (if *mv-mode-elision*
        (let ((*in-tail-position* :value)
              (*mv-mode-local* +mv-mode-capture+))
          (compile-expr form))
        (let ((*in-tail-position* nil))
          (compile-expr form)))))

(defun %gf-ic-call-p (name n-args)
  "Whether a call of the global function NAME with N-ARGS arguments goes through a
   call site cache: a one-argument call, not in tail position, of a name
   DEFGENERIC / DEFMETHOD has named."
  (and (= n-args 1)
       (symbolp name)
       (not *cross-compiling*)
       (not (eq *in-tail-position* t))
       (symbol-package name)
       (not (eq (symbol-package name) (find-package "COMMON-LISP")))
       (gethash name *gf-call-names*)))

(defun %invoke-instrs (n-args mode-instrs)
  "The call of a LispFunction whose N-ARGS arguments are on the stack: InvokeN,
   or InvokeNM with the value mode MODE-INSTRS push (see %CALL-SITE-MV-MODE)."
  (if (and mode-instrs (<= n-args 8))
      `(,@mode-instrs (:callvirt ,(invoke-mode-name n-args)))
      `((:callvirt ,(invoke-name n-args)))))

(defun %float-slot-kind (key)
  "Whether the slot KEY holds a raw double (:DOUBLE) or single (:SINGLE)."
  (cond ((member key (cstate-native-double-locals) :test #'equal) :double)
        ((member key (cstate-native-single-locals) :test #'equal) :single)))

(defun %compile-to-long-through-lets (expr)
  "COMPILE-EXPR-TO-LONG of the value of EXPR, looking through value wrappers and
   binding forms to their last form, for a value stored into an Int64 slot."
  (cond
    ((%locally-wrapper-p expr)
     (let ((*lexical-decl-frames* (%push-decl-frame :locally nil (cdr expr))))
       (%compile-to-long-through-lets (car (last expr)))))
    ((not (eq (strip-value-wrappers expr nil) expr))
     (%compile-to-long-through-lets (strip-value-wrappers expr nil)))
    ;; (THE <integer type> X): X as a raw int64, then checked against the type's
    ;; range as the declaration asks.
    ((and (consp expr) (eq (car expr) 'the) (consp (cdr expr)) (consp (cddr expr))
          (null (cdddr expr))
          (let ((r (declared-integer-range (cadr expr))))
            (and r (range-fits-int64-p r) (%exact-integer-type-p (cadr expr)))))
     (let ((r (declared-integer-range (cadr expr))))
       `(,@(%compile-to-long-through-lets (caddr expr))
         ,@(%long-range-check (caddr expr) (list :long (car r) (cdr r))))))
    ((and (consp expr) (member (car expr) '(let let*)) (consp (cdr expr))
          (listp (cadr expr)) (cddr expr)
          (%boolean-branchable-let-p (cadr expr) (cddr expr)))
     (compile-let (cadr expr) (cddr expr) (eq (car expr) 'let*)
                  (lambda (forms)
                    `(,@(%compile-statements (butlast forms))
                      ,@(%compile-to-long-through-lets (car (last forms)))))))
    (t (compile-expr-to-long expr))))

(defun %raw-slot-kind (key)
  "Whether the slot KEY holds a raw double, single or Int64 (:DOUBLE / :SINGLE / :LONG)."
  (or (%float-slot-kind key)
      (and (member key (cstate-long-locals) :test #'equal) :long)))

(defun %tco-raw-slot-args (args entries)
  "COMPILE-DIRECT-CALL-ARGS for a tail self-call whose parameter slots ENTRIES
   include raw ones: the argument for such a slot is computed as that raw value,
   checked to be one when it is not statically."
  (let ((temps (loop for nil in args collect (gen-local "DA"))))
    (cons temps
          (loop for a in args
                for tmp in temps
                for e in entries
                for kind = (%raw-slot-kind (car e))
                append (let ((*in-tail-position* nil) (*in-mv-context* nil))
                         (case kind
                           (:long
                            `((:declare-local ,tmp "Int64")
                              ,@(%compile-to-long-through-lets a)
                              (:stloc ,tmp)))
                           (:double
                            `((:declare-local ,tmp "Double")
                              ,@(if (double-float-typed-p a)
                                    (compile-as-double a)
                                    `(,@(compile-for-single-value a)
                                      (:call "Runtime.TypedArgD")))
                              (:stloc ,tmp)))
                           (:single
                            (if (single-float-typed-p a)
                                `((:declare-local ,tmp "Single")
                                  ,@(compile-as-single a)
                                  (:stloc ,tmp))
                                (let ((obj (gen-local "DAO")))
                                  `((:declare-local ,obj "LispObject")
                                    ,@(compile-for-single-value a)
                                    (:stloc ,obj)
                                    (:ldloc ,obj) (:call "Runtime.CheckArgSingle")
                                    (:declare-local ,tmp "Single")
                                    (:ldloc ,obj) (:unbox-single)
                                    (:stloc ,tmp)))))
                           (t
                            `((:declare-local ,tmp "LispObject")
                              ,@(compile-expr a)
                              (:stloc ,tmp)))))))))

(defun %pre-call-reset-elidable-p ()
  "True when the call being compiled is in a single-value position: its result
   is unwrapped right after the call and nothing reads the multiple-values
   channel for it, so the channel need not be emptied in front of the call."
  (and (not *in-mv-context*) (not *in-tail-position*)))

(defun compile-named-call (name args)
  ;; xref: single choke point for every named call: all the fast-path
  ;; return-froms below (self-call, CLOS reader/writer IC, struct accessor,
  ;; local flet/labels) are branches INSIDE this function, so recording at
  ;; entry catches them all.
  (let ((alt (%renamed-callee name)))
    (when alt
      (return-from compile-named-call (compile-named-call alt args))))
  (%note-unknown-call)
  (xref-record-call name)
  (block compile-named-call
    ;; Self-TCO: if in tail position and calling current function, emit loop
    ;; Use symbol identity (eq) not just name string to avoid cross-package false matches
    ;; (e.g. uiop/os:getenv calling dotcl:getenv must not be treated as self-recursion)
    ;; Skip TCO when a local function (flet/labels) shadows the defun name
    (let* ((name-str (mangle-name name))
           (n-args (length args))
           ;; (ARGS) when a tail self-call could loop with these arguments, as
           ;; the parameters receive them. A &key function's shared body takes
           ;; its keys positionally, so there the call is spread into that shape
           ;; and a call that merely has the same count does not match.
           (tco-match
             (let ((ks (cstate-tco-key-shared)))
               (if (and ks (eq (car ks) (cstate-tco-param-entries)))
                   (let ((spread (%key-shared-tco-args args (cadr ks) (cddr ks))))
                     (and spread (list spread)))
                   (and (= n-args (length (cstate-tco-param-entries)))
                        (list args))))))
      (when (and (or (eq *in-tail-position* t)
                     ;; The tail of a BLOCK that is the tail of the body (what a
                     ;; (COND ...) of the NEW-LET package expands to): the call's
                     ;; value is the body's value, and the jump leaves the block.
                     (and (eq *in-tail-position* :block-value)
                          (not *in-try-block*) (not (cstate-tco-in-try-catch))))
                 ;; try/finally (special-var LET) suppresses TCO, but handler-case's
                 ;; try/catch allows it via the tco-in-try-catch slot (`leave`, not `br`)
                 (or (cstate-tco-in-try-catch) (not *in-try-block*))
                 (cstate-tco-self-name)
                 ;; Skip TCO when a different local function shadows the name;
                 ;; allow when the shadow IS the labels fn being compiled.
                 (let ((lf (local-function-entry name-str)))
                   (or (null lf)
                       (and (cstate-tco-local-fn-key)
                            (string= (second lf) (cstate-tco-local-fn-key)))))
                 (if (cstate-tco-self-symbol)
                     (eq name (cstate-tco-self-symbol))
                     (string= name-str (cstate-tco-self-name)))
                 (self-call-shortcut-p name)
                 tco-match)
        (let* ((args (car tco-match))
               (typed-self (cstate-typed-self))
               (raw-args nil)
               (use-native-tco (and (not typed-self)
                                    (cstate-native-self-name)
                                    ;; A native self's parameters are all
                                    ;; declared FIXNUM.
                                    (every #'fixnum-wrap-typed-p args)))
               (spec-slow nil)
               (da (cond
                     ((and typed-self (%speculative-typed-self-p typed-self))
                      (multiple-value-bind (temps eval slow boxed)
                          (%speculative-self-call-parts args (second typed-self))
                        (when slow
                          (setq spec-slow
                                `((:label ,slow)
                                  ,@(%speculative-fallback-call (first typed-self) (length temps) boxed))))
                        (cons temps eval)))
                     ;; Typed body: each argument as the raw value its
                     ;; parameter's slot holds, checked as the entry would.
                     (typed-self
                      (let ((temps (loop for nil in args collect (gen-local "DA"))))
                        (cons temps
                              (loop for a in args
                                    for spec in (second typed-self)
                                    for tmp in temps
                                    append `((:declare-local ,tmp ,(%typed-slot-type spec))
                                             ,@(compile-typed-value a spec)
                                             (:stloc ,tmp))))))
                     (use-native-tco (compile-direct-call-args-long args))
                     ((some (lambda (e) (%raw-slot-kind (car e)))
                            (cstate-tco-param-entries))
                      (setq raw-args t)
                      (%tco-raw-slot-args args (cstate-tco-param-entries)))
                     (t (compile-direct-call-args args))))
               (temps (car da))
               (eval-instrs (cdr da))
               (store-instrs
                 (if (or use-native-tco typed-self)
                     ;; Native body: all params are Int64, temps are Int64 -> direct store
                     (loop for tmp in temps
                           for (key . boxed-p) in (cstate-tco-param-entries)
                           for i from 0
                           append `((:ldloc ,tmp) (:stloc ,key)
                                    ,@(%frame-set-instrs-for-key
                                       key (if typed-self
                                               (case (car (nth i (second typed-self)))
                                                 (:double :double) (:object nil) (t :long))
                                               :long))))
                     ;; Normal body: LispObject temps -> LispObject or boxed params
                     (loop for tmp in temps
                           for (key . boxed-p) in (cstate-tco-param-entries)
                           if boxed-p
                             ;; A fresh cell per iteration: a closure made by an
                             ;; earlier iteration holds the previous cell, and writing
                             ;; through it would change what that closure sees.
                             append (if *emit-source-lines*
                                        `((:ldloc ,tmp) (:newobj "LispBox") (:stloc ,key))
                                        `((:ldloc ,tmp) (:call "Runtime.NewBox")
                                          (:stloc ,key)))
                           else if (%float-slot-kind key)
                             append `((:ldloc ,tmp) (:stloc ,key)
                                      ,@(%frame-set-instrs-for-key key (%float-slot-kind key)))
                           else if (and raw-args (member key (cstate-long-locals) :test #'equal))
                             append `((:ldloc ,tmp) (:stloc ,key)
                                      ,@(%frame-set-instrs-for-key key :long))
                           else if (member key (cstate-long-locals) :test #'equal)
                             ;; A FIXNUM-declared parameter promoted to a raw
                             ;; Int64 slot: the temp is still a LispObject
                             ;; (the arguments are evaluated generically here),
                             ;; so the slot's representation is restored on the
                             ;; way in.
                             append `((:ldloc ,tmp) (:unbox-fixnum) (:stloc ,key)
                                      ,@(%frame-set-instrs-for-key key :long))
                           else
                             ;; A tail self-call rebinds the parameters in place and
                             ;; loops, staying in one frame: so the debug frame has
                             ;; to follow, or it would show the arguments of the
                             ;; first iteration forever.
                             append `((:ldloc ,tmp) (:stloc ,key)
                                      ,@(%frame-set-instrs-for-key key))))))
          (return-from compile-named-call
            `(,@eval-instrs
              ,@store-instrs
              ,@(cstate-tco-leave-instrs)
              ;; Back-edge safepoint: a TCO'd self-call never passes a checked
              ;; Invoke entry, so poll here or the loop is unstoppable.
              ,@(unless (cstate-no-safepoint)
                  '((:call "ConditionSystem.PollInterrupt")))
              ;; handler-case try/catch: use `leave` to exit cleanly.
              ;; try/finally (special-var LET) already suppressed above via *in-try-block*.
              ,(cond ((cstate-tco-in-try-catch)
                      `(:leave ,(cstate-tco-loop-label)))
                     ;; From inside a block: it may be a try region.
                     ((eq *in-tail-position* :block-value)
                      `(:leave ,(if (and (not typed-self) (not use-native-tco)
                                         (%tco-args-checked-p args))
                                    (second (cstate-tco-checked))
                                    (cstate-tco-loop-label))))
                     ((and (not typed-self) (not use-native-tco)
                           (%tco-args-checked-p args))
                      `(:br ,(second (cstate-tco-checked))))
                     (t `(:br ,(cstate-tco-loop-label))))
              ,@spec-slow))))
      ;; Mutual-TCO: tail call to a labels sibling -> update shared params + br TCOLOOP
      (when (and (eq *in-tail-position* t)
                 (or (cstate-tco-in-try-catch) (not *in-try-block*))
                 (cstate-labels-mutual-tco))
        (let ((mtco (assoc name-str (cstate-labels-mutual-tco) :test #'string=)))
          (when mtco
            (let* ((fn-index (second mtco))
                   (which-fn-key (third mtco))
                   (tcoloop-label (fourth mtco))
                   (shared-param-keys (fifth mtco)))
              (when (= n-args (length shared-param-keys))
                (let* ((da (if (some #'%raw-slot-kind shared-param-keys)
                               ;; A raw Int64 shared slot (see
                               ;; %LABELS-MUTUAL-LONG-POSITIONS): that argument is
                               ;; computed and checked as an int64, as for a
                               ;; self tail call into a raw parameter.
                               (%tco-raw-slot-args args
                                                   (mapcar (lambda (k) (cons k nil))
                                                           shared-param-keys))
                               (compile-direct-call-args args)))
                       (temps (car da))
                       (eval-instrs (cdr da)))
                  (return-from compile-named-call
                    `(,@eval-instrs
                      ,@(loop for tmp in temps
                              for key in shared-param-keys
                              append `((:ldloc ,tmp) (:stloc ,key)))
                      (:ldc-i4 ,fn-index)
                      (:stloc ,which-fn-key)
                      ,@(cstate-tco-leave-instrs)
                      ,@(unless (cstate-no-safepoint)
                          '((:call "ConditionSystem.PollInterrupt")))
                      ,(if (cstate-tco-in-try-catch)
                           `(:leave ,tcoloop-label)
                           `(:br ,tcoloop-label))))))))))
      ;; Non-tail self-call in a typed body: straight to the body method with
      ;; raw arguments, and the raw result boxed for this generic context.
      (when (and (cstate-typed-self) (typed-self-call-p (cons name args)))
        (return-from compile-named-call
          `(,@(compile-typed-self-call (cons name args))
            ,@(%box-typed-result (third (cstate-typed-self))))))
      ;; Non-tail self-call fast path: reuse LispFunction cached at body entry.
      (when (%self-shortcut-call-p name args)
        (let* ((skip-reset (single-value-form-p (cons name args)))
               (da (compile-direct-call-args args))
               (temps (car da))
               (eval-instrs (cdr da)))
          (let ((mode (unless skip-reset (%call-site-mv-mode args name t)))
                (tr (and *throw-return-forward* (not *in-finally-block*)
                         (<= n-args 4) (cstate-throw-return))))
            (return-from compile-named-call
              `(,@eval-instrs
                ,(if (eq (cstate-self-fn-local) :arg0) '(:ldarg 0)
                     `(:ldloc ,(cstate-self-fn-local)))
                ,@(unless (or skip-reset (%pre-call-reset-elidable-p)) '((:call "MultipleValues.Reset")))
                ,@(loop for tmp in temps append `((:ldloc ,tmp)))
                ,@(if tr
                      ;; Pass this function's claimed CATCH on to the callee; a
                      ;; THROW it returned is returned on from here.
                      (destructuring-bind (claim-key exit-label value-key used state-key) tr
                        (declare (ignore state-key))
                        (setf (car used) t)
                        (let ((r (gen-local "TRFWD")) (cont (gen-label "TRCONT")))
                          `(,@mode
                            (:ldloc ,claim-key)
                            (:call ,(format nil "ThrowReturn.Forward~D~:[~;M~]" n-args mode))
                            (:declare-local ,r "LispObject")
                            (:stloc ,r) (:ldloc ,r)
                            (:call "ThrowReturn.IsReturned")
                            (:brfalse ,cont)
                            (:call "ThrowReturn.TakePending")
                            (:stloc ,value-key)
                            (:leave ,exit-label)
                            (:label ,cont)
                            (:ldloc ,r))))
                      (%invoke-instrs n-args mode))))))))
    ;; The reader of a (:TYPE VECTOR) structure is the AREF its DEFUN computes.
    (let ((a (%typed-vector-struct-read (cons name args))))
      (when a
        (return-from compile-named-call (compile-expr a))))
    ;; Inline struct accessor: (accessor-name obj) -> StructRefI with raw int index
    ;; Only when not shadowed by a local function (flet/labels)
    (when (and (symbolp name)
               (= (length args) 1)
               (not (local-function-entry name)))
      (let ((slot-idx (gethash name *struct-accessors*)))
        (when slot-idx
          (return-from compile-named-call
            (%compile-struct-read (car args) slot-idx
                                  (struct-slot-ref-type (cons name args)))))))
    ;; Struct predicate: (pt-p x) -> (typep x 'pt), the predicate's own definition.
    (when (and (symbolp name)
               (= (length args) 1)
               (not *cross-compiling*)
               (not (local-function-entry name))
               (not (member name *notinline-functions*)))
      (let ((sname (gethash name *struct-predicates*)))
        (when (and sname (not (%global-notinline-p name)))
          (return-from compile-named-call (compile-expr `(typep ,(car args) ',sname))))))
    ;; Keyword struct constructor called with constant keywords: build the instance
    ;; here instead of calling it. The &key call is what costs, the argument array
    ;; and the keyword scan, while the constructor body is one %MAKE-STRUCT of the
    ;; slot values in slot order, which is what this rewrites to. Declines (leaving
    ;; the ordinary call) whenever the keywords are not statically resolvable.
    (when (and (symbolp name)
               (not *cross-compiling*)
               (not (local-function-entry name))
               (not (member name *notinline-functions*)))
      (let ((entry (or (gethash name *struct-keyword-ctors*)
                       (gethash name *typed-struct-keyword-ctors*))))
        (when (and entry (not (%global-notinline-p name)))
          (let ((form (%struct-ctor-direct-form entry args)))
            (when form
              (return-from compile-named-call (compile-expr form)))))))
    ;; BOA struct constructor with only required parameters, each a slot: the keyword
    ;; call with the arguments paired to the parameters' keywords, built the same way.
    (when (and (symbolp name)
               (not *cross-compiling*)
               (not (local-function-entry name))
               (not (member name *notinline-functions*)))
      (let ((entry (gethash name *struct-boa-ctors*)))
        (when (and entry (not (%global-notinline-p name))
                   (listp args) (= (length args) (length (fifth entry))))
          (if (%boa-args-need-no-check-p entry args)
              (let ((form (%struct-ctor-direct-form
                           (subseq entry 0 4)
                           (loop for k in (fifth entry) for a in args append (list k a)))))
                (when form
                  (return-from compile-named-call (compile-expr form))))
              (let ((form (%boa-guarded-form name entry args)))
                (when form
                  (return-from compile-named-call (compile-expr form))))))))
    ;; Inline CLOS simple-reader accessor: (reader obj) -> Runtime.ReaderIC(obj, cell),
    ;; a per-call-site monomorphic inline cache. On a warm hit it reads the slot straight
    ;; from the instance vector (no GF resolution, no dispatch, no name->index lookup); any
    ;; miss re-resolves and anything that isn't a plain instance-slot simple reader falls
    ;; back to full dispatch. The DEFCLASS-populated registry is only a
    ;; compile-time hint that NAME is likely a reader; ReaderIC re-validates at run time
    ;; (SimpleReaderSlot flag + epoch), so a redefined/extended accessor stays correct.
    (when (and (symbolp name)
               (symbol-package name)
               (not *cross-compiling*)
               (= (length args) 1)
               (not (local-function-entry name))
               (gethash name *clos-accessor-readers*))
      (return-from compile-named-call
        `(,@(let ((*in-tail-position* nil) (*in-mv-context* nil))
              (compile-expr (car args)))
          (:reader-ic ,(symbol-name name)
                      ,(%package-physical-name (symbol-package name))))))
    ;; Inline CLOS simple-writer accessor: ((setf writer) newval obj) ->
    ;; Runtime.WriterIC(newval, obj, cell). Twin of :reader-ic above, same hint/re-validate
    ;; split. The two argument forms are spilled to locals first (CIL forbids entering a
    ;; try region with a non-empty stack, and either form may be a block/loop), then loaded
    ;; in the (SETF name) GF's own order so evaluation order is unchanged.
    (when (and (consp name)
               (symbolp (car name)) (string= (symbol-name (car name)) "SETF")
               (consp (cdr name)) (symbolp (cadr name)) (symbol-package (cadr name))
               (not *cross-compiling*)
               (= (length args) 2)
               (not (local-function-entry name))
               (gethash (cadr name) *clos-accessor-writers*))
      (let ((v-tmp (gen-local "WICV"))
            (o-tmp (gen-local "WICO"))
            (accessor (cadr name)))
        (return-from compile-named-call
          `((:declare-local ,v-tmp "LispObject")
            ,@(let ((*in-tail-position* nil) (*in-mv-context* nil))
                (compile-expr (first args)))
            (:stloc ,v-tmp)
            (:declare-local ,o-tmp "LispObject")
            ,@(let ((*in-tail-position* nil) (*in-mv-context* nil))
                (compile-expr (second args)))
            (:stloc ,o-tmp)
            (:ldloc ,v-tmp) (:ldloc ,o-tmp)
            (:writer-ic ,(symbol-name accessor)
                        ,(%package-physical-name (symbol-package accessor)))))))
    ;; A global function whose declaimed FTYPE gives it a typed entry: raw
    ;; arguments straight into that entry, the raw result boxed for this generic
    ;; context. Not in tail position of an ordinary body, where the ordinary call
    ;; is a tail call.
    (when (and (symbolp name)
               ;; In a typed body the tail value is the raw result, so a call
               ;; there is never the ordinary tail call: through the typed entry
               ;; it can be a typed one (FindTypedTailSites).
               (or (not (eq *in-tail-position* t)) (cstate-typed-self))
               (not (local-function-entry name)))
      (let ((specs (typed-call-specs name args)))
        (when specs
          (return-from compile-named-call
            (if (and (consp *typed-call-raw-request*)
                     (eq args (cdr (car *typed-call-raw-request*)))
                     (eq (car (cdr specs)) (cdr *typed-call-raw-request*)))
                (progn (setq *typed-call-raw-request* :done)
                       (compile-typed-call name args specs))
                `(,@(compile-typed-call name args specs)
                  ,@(%box-typed-result (cdr specs))))))))
    ;; --- original compile-named-call body (unchanged) ---
    ;; Compile args first (into temp), then load function and invoke.
    ;; This ensures the stack is empty during arg evaluation, which is
    ;; required by CIL when args contain try blocks (e.g. loop with block).
    (let ((args-tmp (gen-local "NCARGS"))
          (name-str (mangle-name name))
          (n-args (length args))
          (local-fn (local-function-entry name))
          (skip-reset (single-value-form-p (cons name args))))
    (if local-fn
        ;; Local function (flet/labels): load from local or box, cast, invoke
        (%with-exit-token-check local-fn
        (let ((key (second local-fn))
              (boxed-p (third local-fn))
              (caps (fourth local-fn)))
          ;; Capture-lifted function (see %LIFT-CAPTURES): the variables its body
          ;; used to close over are passed as trailing arguments. Only legal while
          ;; each one still resolves to the SLOT it had where the FLET was written
          ;; -- a shadowing binding, or a call from inside a nested closure that
          ;; captured its own copy, gives a different slot, and then the lifted
          ;; compile is abandoned for the ordinary closure path.
          (when caps
            (dolist (c caps)
              (unless (eq (lookup-local (car c)) (cdr c))
                (throw (%lift-capture-tag local-fn) :lift-aborted)))
            (setq args (append args (mapcar #'car caps))
                  n-args (length args)))
          (if (<= n-args 8)
              ;; Direct invoke for small arg count (0-8 args, no array allocation)
              (let* ((da (compile-direct-call-args args))
                     (temps (car da))
                     (eval-instrs (cdr da)))
                `(,@eval-instrs
                  ,@(if boxed-p
                        `((:ldloc ,key) (:ldc-i4 0) (:ldelem-ref))
                        `((:ldloc ,key)))
                  (:castclass "LispFunction")
                  ,@(unless (or skip-reset (%pre-call-reset-elidable-p)) '((:call "MultipleValues.Reset")))
                  ,@(loop for tmp in temps append `((:ldloc ,tmp)))
                  ,@(%invoke-instrs n-args (unless skip-reset (%call-site-mv-mode args)))))
              `((:declare-local ,args-tmp "LispObject[]")
                ,@(compile-args-array args) (:stloc ,args-tmp)
                ,@(if boxed-p
                      `((:ldloc ,key) (:ldc-i4 0) (:ldelem-ref))
                      `((:ldloc ,key)))
                (:castclass "LispFunction")
                ,@(unless (or skip-reset (%pre-call-reset-elidable-p)) '((:call "MultipleValues.Reset")))
                (:ldloc ,args-tmp)
                (:callvirt "LispFunction.Invoke")))))
        ;; Not a local function. In a Lisp-2 the operator position never names a
        ;; lexical variable, so a symbol that is a boxed local *variable*
        ;; (mutated + captured, hence living in a LispObject[1] cell) and happens
        ;; to share a global function's name must still call the GLOBAL function
        ;; here: it must NOT funcall the variable's cell. Boxed local *functions*
        ;; (flet/labels, including ones captured into a closure and re-established
        ;; in *local-functions*) are handled by the local-fn branch above. So
        ;; always take the global-function path.
        ;; Global function: use symbol-based lookup (fixes flat namespace
        ;; collision). A (setf SYM) name resolves via the TARGET symbol's
        ;; SetfFunction (symbol identity), NOT via the "(SETF NAME)" string path:
        ;; CilAssembler.GetFunction does a cross-package name search for (setf ...)
        ;; names, so a same-named accessor in another package (e.g. clump's
        ;; (setf parent) vs spatial-trees' (setf parent)) could be picked up by
        ;; iteration order, dispatching to the wrong GF.
        (let* ((setf-sym-p (and (consp name) (eq (car name) 'setf) (symbolp (cadr name))))
                     (load-fn (cond (setf-sym-p
                                     `(,@(compile-sym-lookup (cadr name))
                                       (:castclass "Symbol")
                                       (:call "CilAssembler.GetSetfFunctionBySymbol")))
                                    ((symbolp name)
                                     `(,@(compile-fn-sym-lookup name)
                                       (:castclass "Symbol")
                                       (:call "CilAssembler.GetFunctionBySymbol")))
                                    (t
                                     `((:ldstr ,(mangle-name name))
                                       (:call "CilAssembler.GetFunction"))))))
                (if (<= n-args 8)
                    (let* ((mode-instrs (unless skip-reset (%call-site-mv-mode args name)))
                           (same-file (%same-file-call-p name n-args))
                           (gf-ic (and (not same-file) (%gf-ic-call-p name n-args)))
                           (call-instrs
                             (cond
                               ((or same-file
                                    (and (not gf-ic) (%same-file-forward-call-p name n-args)))
                                `(,@mode-instrs
                                  (:call-same-file ,(%package-physical-name (symbol-package name))
                                                   ,(mangle-name name) ,n-args
                                                   ,@(when mode-instrs '(:mode)))))
                               (gf-ic
                                `(,@mode-instrs
                                  (:gf-ic1 ,(symbol-name name)
                                           ,(%package-physical-name (symbol-package name))
                                           ,@(when mode-instrs '(:mode)))))
                               (t (%invoke-instrs n-args mode-instrs)))))
                      (if (and (symbolp name) (every #'simple-expr-p args))
                          ;; Fast path: simple args -> skip temps, push directly
                          `(,@load-fn
                            ,@(unless (or skip-reset (%pre-call-reset-elidable-p)) '((:call "MultipleValues.Reset")))
                            ,@(loop for arg in args
                                    append (let ((*in-tail-position* nil) (*in-mv-context* nil)) (compile-expr arg)))
                            ,@call-instrs)
                          (let* ((da (compile-direct-call-args args))
                                 (temps (car da))
                                 (eval-instrs (cdr da)))
                            `(,@eval-instrs
                              ,@load-fn
                              ,@(unless (or skip-reset (%pre-call-reset-elidable-p)) '((:call "MultipleValues.Reset")))
                              ,@(loop for tmp in temps append `((:ldloc ,tmp)))
                              ,@call-instrs))))
                    `((:declare-local ,args-tmp "LispObject[]")
                      ,@(compile-args-array args) (:stloc ,args-tmp)
                      ,@load-fn
                      ,@(unless (or skip-reset (%pre-call-reset-elidable-p)) '((:call "MultipleValues.Reset")))
                      (:ldloc ,args-tmp)
                      (:callvirt "LispFunction.Invoke"))))))))


;;; ============================================================
;;; if
;;; ============================================================

(defun %struct-type-test-type-p (type)
  "TYPE when it names a standard structure DEFSTRUCT recorded, else NIL."
  (and (not *cross-compiling*)
       (symbolp type)
       (let ((info (gethash type *struct-info*)))
         (and info (null (getf info :type-option))))))

(defun %struct-raw-inline-count (layout)
  "The raw slot count of a *STRUCT-RAW-LAYOUTS* layout when its instances keep
   them in fields (LispStructR), else NIL."
  (let ((k (count-if (lambda (cell) (and cell (>= (car cell) 0))) layout)))
    (and (<= 1 k 4) k)))

(defun %struct-own-representation (name info)
  "The representation of NAME's own instances: 0 for the array-backed
   LispStruct, 1 to 4 for LispStruct1 .. LispStruct4, 5 for
   LispStructR, 6 for LispStructRB."
  (let ((slots (getf info :slots))
        (raw (gethash name *struct-raw-layouts*)))
    (cond (raw (let ((k (%struct-raw-inline-count (cdr raw)))
                     (n (length (cdr raw))))
                 ;; 6: up to four slots, some raw and some boxed (LispStructRB)
                 (cond ((null k) 0)
                       ((and (<= n 4) (> n k)) 6)
                       (t 5))))
          ((or (null slots) (> (length slots) 4)) 0)
          (t (length slots)))))

(defun %struct-includes-p (child ancestor)
  (loop for p = (getf (gethash child *struct-info*) :parent)
          then (getf (gethash p *struct-info*) :parent)
        while p
        thereis (eq p ancestor)))

(defun %struct-type-representations (name)
  "The representations a TYPEP of NAME can meet, or NIL for the general test."
  (let ((versions (gethash name *struct-layout-versions*))
        (info (gethash name *struct-info*)))
    (when (and versions (eql (car versions) 0)
               info (null (getf info :type-option)))
      (let ((reps (list (%struct-own-representation name info)))
            (usable t))
        (maphash
         (lambda (other other-info)
           (when (%struct-includes-p other name)
             (let ((other-versions (gethash other *struct-layout-versions*)))
               (if (and other-versions (eql (car other-versions) 0)
                        (null (getf other-info :type-option)))
                   (pushnew (%struct-own-representation other other-info) reps)
                   (setq usable nil)))))
         *struct-info*)
        (when usable (sort reps #'<))))))

(defun %struct-representations-mask (reps)
  (loop for rep in reps sum (ash 1 rep)))

(defun %struct-array-reps-stable-p (name)
  "True when NAME itself is array-backed at compile time."
  (let ((info (gethash name *struct-info*))
        (versions (gethash name *struct-layout-versions*)))
    (and info versions (eql (car versions) 0)
         (eql (%struct-own-representation name info) 0)
         (let ((slots (getf info :slots)))
           (or (gethash name *struct-raw-layouts*)
               (> (length slots) 4))))))

(defun %struct-typep-name-instrs (type)
  (let ((reps (%struct-type-representations type)))
    (cond ((null reps)
           '((:call "LispStruct.TypeNameOf")))
          ((and (equal reps '(0)) (%struct-array-reps-stable-p type))
           '((:call "LispStruct.TypeNameOfStruct")))
          ((or (equal reps '(5)) (equal reps '(6)))
           '((:call "LispStruct.TypeNameOfRawInline")))
          (t
           `((:ldc-i4 ,(%struct-representations-mask reps))
             (:call "LispStruct.TypeNameOfKnown"))))))

(defun %struct-known-mask (type)
  (let ((reps (%struct-type-representations type)))
    (and reps (%struct-representations-mask reps))))

(defun compile-struct-typep (obj type)
  "Inline structure TYPEP; follows the instance's type name and :INCLUDE parents."
  (let ((not-struct (gen-label "STNOT"))
        (no-match (gen-label "STNO"))
        (found (gen-label "STYES"))
        (loop-label (gen-label "STLOOP"))
        (end-label (gen-label "STEND")))
    `(,@(let ((*in-tail-position* nil) (*in-mv-context* nil))
          (compile-expr obj))
      ,@(%struct-typep-name-instrs type)
      (:dup)
      (:brfalse ,not-struct)
      (:castclass "Symbol")
      (:label ,loop-label)
      (:dup)
      ,@(compile-quoted type)
      (:ceq)
      (:brtrue ,found)
      (:call "Symbol.get_StructParent")
      (:castclass "Symbol")
      (:dup)
      (:brtrue ,loop-label)
      (:pop)
      (:label ,no-match)
      (:ldc-i4 0)
      (:br ,end-label)
      (:label ,found)
      (:pop)
      (:ldc-i4 1)
      (:br ,end-label)
      (:label ,not-struct)
      (:pop)
      (:ldc-i4 0)
      (:label ,end-label))))

(defun compile-if-fused-comparison-p (cond-expr)
  "If cond-expr is a binary comparison suitable for fused comparison+branch,
   return (:binary method-name) or (:unary method-name).
   Returns nil otherwise."
  (when (and (consp cond-expr)
             (symbolp (car cond-expr))
             ;; Don't fuse if the comparison is a local function (flet/labels shadowing)
             (not (local-function-entry (car cond-expr))))
    (let ((op (car cond-expr))
          (nargs (length (cdr cond-expr)))
          (args (cdr cond-expr)))
      (cond
        ;; The absent-key test of a &key function's shared body.
        ((and (eq op '%key-absent-p) (= nargs 1))
         (list :unary "AbsentKey.Is" args))
        ;; Special case: (= x 0) or (= 0 x) -> zerop optimization. An X the
        ;; typed paths can compute raw is compared raw: the zerop entry takes an
        ;; object, so an Int64 or double X was boxed only to be compared.
        ((and (eq op '=) (= nargs 2)
              (or (eql (second cond-expr) 0) (eql (third cond-expr) 0)))
         (let ((non-zero-arg (if (eql (second cond-expr) 0) (third cond-expr) (second cond-expr))))
           (cond ((fixnum-typed-p non-zero-arg)
                  (list :fixnum-cmp :eq (list non-zero-arg 0)))
                 ((float-typed-p non-zero-arg)
                  (list :double-cmp :eq (list non-zero-arg 0d0)))
                 (t (list :unary "Runtime.IsTrueZerop" (list non-zero-arg))))))
        ;; Float-typed fast path: both args statically float -> native r8 compare.
        ;; Emitted as compile-double-cmp, which widens a single-float operand.
        ;;
        ;; Mixing formats is the ordinary case, not an exotic one: a literal like
        ;; 4.0 reads as a single float, so (> (abs z) 4.0) on a double had one
        ;; operand of each format and fell off this path entirely -- the double
        ;; got boxed and the comparison went through the generic entry.
        ((and (= nargs 2)
              (member op '(< > <= >= = /=))
              (float-typed-p (first args))
              (float-typed-p (second args)))
         (list :double-cmp
               (ecase op (< :lt) (> :gt) (<= :le) (>= :ge) (= :eq) (/= :ne))
               args))
        ;; Fixnum-typed fast path: both args statically fixnum -> native i8 compare.
        ;; Emitted as compile-fixnum-cmp which leaves an i4 (0/1) on stack.
        ((and (= nargs 2)
              (member op '(< > <= >= = /=))
              (fixnum-typed-p (first args))
              (fixnum-typed-p (second args)))
         (list :fixnum-cmp
               (ecase op (< :lt) (> :gt) (<= :le) (>= :ge) (= :eq) (/= :ne))
               args))
        ;; (< (1+ i) n), (<= (+ i 2) n) ...: a sum or difference of fixnum variables or
        ;; literals, which may leave the fixnum range, against such an operand:
        ;; compared as the integers they are without making any of them an object.
        ((and (= nargs 2)
              (member op '(< > <= >= = /=))
              (%sum-cmp-plan op args))
         (list :sum-cmp (%sum-cmp-plan op args) args))
        ;; A raw u64 local against a u64 local, a non-negative fixnum constant or
        ;; a fixnum variable: an unsigned machine compare.
        ((and (= nargs 2)
              (member op '(< > <= >= = /=))
              (u64-cmp-operands
               (ecase op (< :lt) (> :gt) (<= :le) (>= :ge) (= :eq) (/= :ne)) args))
         (list :u64-cmp
               (ecase op (< :lt) (> :gt) (<= :le) (>= :ge) (= :eq) (/= :ne))
               args))
        ;; Two operands that are (unsigned-byte 64) words whatever their values (an element or a local
        ;; of that type, a constant below 2^64, a LOGAND / LDB with such a mask): an unsigned machine
        ;; compare of the words, the sums and masks of the operands computed in the 64-bit lane.
        ((and (= nargs 2)
              (member op '(< > <= >= = /=))
              (not *cross-compiling*)
              (not *u64-word-cmp-off*)
              (%u64-word-operand-p (first args))
              (%u64-word-operand-p (second args))
              (not (and (integerp (first args)) (integerp (second args)))))
         (list :u64w-cmp
               (ecase op (< :lt) (> :gt) (<= :le) (>= :ge) (= :eq) (/= :ne))
               args))
        ;; EQL / EQUAL / EQUALP of two fixnum-typed operands is =: on integers
        ;; all three compare by value. The generic entries take objects, so a
        ;; raw slot or an Int64 local was boxed only to be compared; for EQUALP
        ;; it was also a full call through the symbol.
        ((and (= nargs 2)
              (member op '(eql equal equalp))
              (fixnum-typed-p (first args))
              (fixnum-typed-p (second args)))
         (list :fixnum-cmp :eq args))
        ;; Character comparison whose operands' codes are reachable without
        ;; building a character: a literal, a local declared CHARACTER, or a
        ;; string reference. Comparing characters is comparing codes, so this
        ;; lowers to the same integer compare the fixnum path uses -- and the
        ;; boolean object the generic entry returns, plus the IsTruthy that
        ;; tests it, both disappear.
        ((and (= nargs 2)
              (member op '(char= char/= char< char> char<= char>=))
              (char-code-operand (first args))
              (char-code-operand (second args)))
         (list :char-cmp
               (ecase op
                 (char< :lt) (char> :gt) (char<= :le)
                 (char>= :ge) (char= :eq) (char/= :ne))
               args))
        ;; CHAR-EQUAL / CHAR-NOT-EQUAL of operands whose codes are reachable (a literal, a CHARACTER
        ;; local, a string reference, a CHAR-UPCASE / CHAR-DOWNCASE of one of those): the two codes
        ;; are case-folded as raw integers and compared, with no character object built for either.
        ((and (= nargs 2)
              (member op '(char-equal char-not-equal))
              (not (local-function-entry op))
              (char-code-operand (first args))
              (char-code-operand (second args)))
         (list :char-cmp (if (eq op 'char-equal) :eq-ci :ne-ci) args))
        ;; CHAR= / CHAR/= / EQL / EQ with a character literal on one side and an operand whose code
        ;; is not reachable without building a character (an untyped local, a call result): the
        ;; literal's code goes in as an immediate and the call returns a bool, so there is no
        ;; second object to load and test.
        ((and (= nargs 2) (member op '(char= char/= eq eql)) (not (local-function-entry op))
              (let ((l1 (%char-literal-operand (first args))) (l2 (%char-literal-operand (second args))))
                (or (and l2 (not l1)) (and l1 (not l2)))))
         (let* ((l1 (%char-literal-operand (first args)))
                (lit (or l1 (%char-literal-operand (second args))))
                (other (if l1 (second args) (first args))))
           (list :char-lit
                 (ecase op
                   (char= "Runtime.IsTrueCharEqCode") (char/= "Runtime.IsTrueCharNeCode")
                   ((eq eql) "Runtime.IsTrueEqlCode"))
                 (list other (char-code lit)))))
        ;; (CHAR<= #\0 x #\9): the range test of one operand against two literal ends, one call with both
        ;; ends as immediates (a reachable code is read raw and compared as an unsigned offset).
        ((%char-between-plan op args)
         (list :char-lit "Runtime.IsTrueCharBetweenCode" (%char-between-plan op args)))
        ;; (CHAR<= x #\9) and the like: the operand against the literal's code.
        ((%char-literal-cmp-plan op args)
         (let ((plan (%char-literal-cmp-plan op args)))
           (list :char-lit (first plan) (list (second plan) (third plan)))))
        ;; The ordering comparisons, two operands whose codes are not both reachable, and the chained
        ;; three-operand forms ((char<= #\0 c #\9) is the usual one): one bool call each.
        ((and (= nargs 2) (member op '(char< char> char<= char>=)) (not (local-function-entry op)))
         (list :binary (ecase op (char< "Runtime.IsTrueCharLt") (char> "Runtime.IsTrueCharGt")
                         (char<= "Runtime.IsTrueCharLe") (char>= "Runtime.IsTrueCharGe"))
               args))
        ((and (= nargs 3) (member op '(char= char< char> char<= char>=)) (not (local-function-entry op)))
         (list :ternary (ecase op (char= "Runtime.IsTrueCharEq3") (char< "Runtime.IsTrueCharLt3")
                          (char> "Runtime.IsTrueCharGt3") (char<= "Runtime.IsTrueCharLe3")
                          (char>= "Runtime.IsTrueCharGe3"))
               args))
        ;; The same two operands neither a literal: CHAR= / CHAR/= as one bool call, not the
        ;; generic entry that builds T / NIL for the branch to unwrap.
        ((and (= nargs 2) (member op '(char= char/=)) (not (local-function-entry op)))
         (list :binary (if (eq op 'char=) "Runtime.IsTrueCharEq" "Runtime.IsTrueCharNe") args))
        ;; CHAR-EQUAL / CHAR-NOT-EQUAL of two operands: one bool call (the case fold of the generic
        ;; entry, without the T / NIL object and the LispChar the call is made through).
        ((and (= nargs 2) (member op '(char-equal char-not-equal)) (not (local-function-entry op)))
         (list :binary (if (eq op 'char-equal) "Runtime.IsTrueCharEqualCI" "Runtime.IsTrueCharNotEqualCI")
               args))
        ;; Binary numeric comparisons (generic path)
        ((and (= nargs 2)
              (cdr (assoc op '((> . "Runtime.IsTrueGt")
                               (< . "Runtime.IsTrueLt")
                               (>= . "Runtime.IsTrueGe")
                               (<= . "Runtime.IsTrueLe")
                               (= . "Runtime.IsTrueNumEq")))))
         (list :binary (cdr (assoc op '((> . "Runtime.IsTrueGt")
                                        (< . "Runtime.IsTrueLt")
                                        (>= . "Runtime.IsTrueGe")
                                        (<= . "Runtime.IsTrueLe")
                                        (= . "Runtime.IsTrueNumEq")))) args))
        ;; Fixnum-typed unary sign predicate -> native i8 compare against 0.
        ;; (zerop (logand ...)) etc. lower the arg via compile-as-long, so a
        ;; native logand feeds ceq directly with no Fixnum.Make round-trip.
        ((and (= nargs 1)
              (member op '(zerop minusp plusp))
              (fixnum-typed-p (first args)))
         (list :fixnum-cmp
               (ecase op (zerop :eq) (minusp :lt) (plusp :gt))
               (list (first args) 0)))
        ;; (evenp x) / (oddp x) of a fixnum: the low bit of the raw value against 0, no T / NIL object.
        ((and (= nargs 1)
              (member op '(evenp oddp))
              (let ((x (first args)))
                (or (fixnum-typed-p x) (and (symbolp x) (u64-native-local-p x)))))
         (compile-if-fused-comparison-p
          (list '= (if (eq op 'evenp) 0 1) (list 'logand (first args) 1))))
        ;; An evenp / oddp the typed paths cannot take raw: the bool entry, not the integerp test, the call that
        ;; answers T or NIL and the truth test of that.
        ((and (= nargs 1) (member op (quote (evenp oddp))))
         (list :unary (if (eq op (quote evenp)) "Runtime.IsTrueEvenp" "Runtime.IsTrueOddp") args))
        ;; Unary predicates: zerop, minusp, plusp
        ((and (= nargs 1)
              (member op '(zerop minusp plusp)))
         (list :unary (cdr (assoc op '((zerop . "Runtime.IsTrueZerop")
                                       (minusp . "Runtime.IsTrueMinusp")
                                       (plusp . "Runtime.IsTruePlusp")))) args))
        ;; (eq x 'sym) / (eql x 'sym) against a symbol literal -> inline
        ;; reference comparison instead of a call. CASE expands to a linear
        ;; COND of these, so a dispatch pays one call per clause it walks past
        ;; (measured ~25 ns each; %MINI-EVAL's 32-key dispatch pays ~0.77 us
        ;; before it reaches the function-call default).
        ((and (= nargs 2)
              (member op '(eq eql))
              (or (%nil-operand-p (first args)) (%nil-operand-p (second args))))
         (list :unary "Runtime.IsNilObj"
               (list (if (%nil-operand-p (first args)) (second args) (first args)))))
        ((and (= nargs 2)
              (member op '(eq eql))
              (or (literal-symbol-operand (first args))
                  (literal-symbol-operand (second args))))
         (list :sym-eq nil args))
        ;; (eql x 5) with a fixnum literal and an operand not known to be a fixnum: the literal goes in as an
        ;; immediate and the call returns a bool, as for a character literal. CASE on integer keys is a
        ;; chain of these.
        ((and (= nargs 2) (eq op 'eql) (not (local-function-entry op))
              (let ((l1 (%int32-literal-operand (first args))) (l2 (%int32-literal-operand (second args))))
                (or (and l2 (not l1)) (and l1 (not l2)))))
         (let* ((l1 (%int32-literal-operand (first args)))
                (lit (or l1 (%int32-literal-operand (second args))))
                (other (if l1 (second args) (first args))))
           (list :char-lit "Runtime.IsTrueEqlInt" (list other lit))))
        ((and (= nargs 2)
              (member op '(eq eql equal equalp)))
         (list :binary (cdr (assoc op '((eq . "Runtime.IsTrueEq")
                                        (eql . "Runtime.IsTrueEql")
                                        (equal . "Runtime.IsTrueEqual")
                                        (equalp . "Runtime.IsTrueEqualp")))) args))
        ;; Unary type predicates: consp, atom, null (as predicate, not as not)
        ((and (= nargs 1)
              (member op '(consp atom listp numberp integerp symbolp stringp simple-vector-p
                           characterp functionp endp %hash-walk-next
                           alpha-char-p upper-case-p lower-case-p alphanumericp)))
         (list :unary (cdr (assoc op '((consp . "Runtime.IsTrueConsp")
                                       (endp . "Runtime.IsTrueEndp")
                                       (%hash-walk-next . "Runtime.IsTrueHashWalkNext")
                                       (atom . "Runtime.IsTrueAtom")
                                       (listp . "Runtime.IsTrueListp")
                                       (numberp . "Runtime.IsTrueNumberp")
                                       (integerp . "Runtime.IsTrueIntegerp")
                                       (symbolp . "Runtime.IsTrueSymbolp")
                                       (stringp . "Runtime.IsTrueStringp")
                                       (simple-vector-p . "Runtime.IsTrueSimpleVectorp")
                                       (characterp . "Runtime.IsTrueCharacterp")
                                       (functionp . "Runtime.IsTrueFunctionp")
                                       (alpha-char-p . "Runtime.IsTrueAlphaCharP")
                                       (upper-case-p . "Runtime.IsTrueUpperCaseP")
                                       (lower-case-p . "Runtime.IsTrueLowerCaseP")
                                       (alphanumericp . "Runtime.IsTrueAlphanumericp")))) args))
        ;; (%fixnum-range-p x LO HI): the test a (typep x '(integer LO HI)) lowers to
        ((and (eq op '%fixnum-range-p) (= nargs 3) (integerp (second args)) (integerp (third args))
              (not (local-function-entry op)))
         (list :fixnum-range (cons (second args) (third args)) (list (first args))))
        ((and (eq op 'typep) (= nargs 2) (not *cross-compiling*)
              (let ((type-arg (second args)))
                (and (consp type-arg) (eq (car type-arg) 'quote) (consp (cadr type-arg))
                     (%typep-int64-range (cadr type-arg)))))
         (list :fixnum-range (%typep-int64-range (cadr (second args))) (list (first args))))
        ;; (typep x '(simple-vector N)): the sized simple-vector test, with no TYPEP of the specifier.
        ((and (eq op 'typep) (= nargs 2)
              (let ((type-arg (second args)))
                (and (consp type-arg) (eq (car type-arg) 'quote)
                     (let ((spec (cadr type-arg)))
                       (and (consp spec) (eq (car spec) 'simple-vector)
                            (consp (cdr spec)) (null (cddr spec))
                            (typep (cadr spec) '(integer 0 2147483647))))))
              (not (local-function-entry 'typep)))
         (list :binary "Runtime.IsSimpleVectorLength"
               (list (first args) (cadr (cadr (second args))))))
        ;; (typep x 'struct) -> inline structure name / :INCLUDE test
        ((and (eq op 'typep) (= nargs 2)
              (let ((type-arg (second args)))
                (and (consp type-arg) (eq (car type-arg) 'quote)
                     (%struct-type-test-type-p (cadr type-arg)))))
         (list :struct-typep (cadr (second args)) (list (first args))))
        ;; (typep x 'known-type) -> IsTrueXxx fused predicate
        ((and (eq op 'typep) (= nargs 2)
              (let ((type-arg (second args)))
                (and (consp type-arg) (eq (car type-arg) 'quote)
                     (symbolp (cadr type-arg)))))
         (let* ((type-name (cadr (second args)))
                (predicate (cdr (assoc type-name
                                  '((cons . "Runtime.IsTrueConsp")
                                    (list . "Runtime.IsTrueListp")
                                    (null . "Runtime.IsNilObj")
                                    (number . "Runtime.IsTrueNumberp")
                                    (integer . "Runtime.IsTrueIntegerp")
                                    (fixnum . "Runtime.IsTrueFixnump")
                                    (bignum . "Runtime.IsTrueBignump")
                                    (ratio . "Runtime.IsTrueRatiop")
                                    (single-float . "Runtime.IsTrueSingleFloatp")
                                    (short-float . "Runtime.IsTrueSingleFloatp")
                                    (double-float . "Runtime.IsTrueDoubleFloatp")
                                    (long-float . "Runtime.IsTrueDoubleFloatp")
                                    (symbol . "Runtime.IsTrueSymbolp")
                                    (string . "Runtime.IsTrueStringp")
                                    (simple-string . "Runtime.IsTrueSimpleStringp")
                                    (simple-vector . "Runtime.IsTrueSimpleVectorp")
                                    (structure-object . "Runtime.IsTrueStructureObjectp")
                                    (condition . "Runtime.IsTrueConditionp")
                                    (character . "Runtime.IsTrueCharacterp")
                                    (function . "Runtime.IsTrueFunctionp")
                                    (hash-table . "Runtime.IsTrueHashTable")
                                    (vector . "Runtime.IsTrueVectorp")
                                    (sequence . "Runtime.IsTrueSequencep")
                                    (array . "Runtime.IsTrueArrayp")
                                    (bit-vector . "Runtime.IsTrueBitVectorp")
                                    (atom . "Runtime.IsTrueAtom"))))))
           (if predicate
               (list :unary predicate (list (first args)))
               ;; Non-standard type: use IsTrueTypep for fused branch
               (list :binary "Runtime.IsTrueTypep" args))))
        (t nil)))))

(defun struct-slot-ref (expr)
  "(OBJ . SLOT-INDEX) when EXPR reads a structure slot at a constant index --
   a DEFSTRUCT accessor call, or the %STRUCT-REF it is lowered to. NIL otherwise.
   A local flet/labels binding the accessor name means the form is a call to
   that, not a slot read."
  (and (consp expr)
       (cond
         ((and (symbolp (car expr)) (= (length expr) 2)
               (not (local-function-entry (car expr))))
          (let ((idx (gethash (car expr) *struct-accessors*)))
            (and idx (cons (cadr expr) idx))))
         ((and (eq (car expr) '%struct-ref) (<= 3 (length expr) 4)
               (integerp (caddr expr)))
          (cons (cadr expr) (caddr expr))))))

(defun %struct-check-name (type-form)
  "The structure name a slot access checks its object against, from the quoted
   name an accessor's expansion carries; NIL when no check is emitted."
  (and (consp type-form) (eq (car type-form) 'quote)
       (symbolp (cadr type-form)) (cadr type-form)
       (not *cross-compiling*)
       (not (compiling-at-safety-0-p))
       (cadr type-form)))

(defun %struct-owner-name (type-form)
  "The structure name an accessor's expansion carries, whatever the safety."
  (and (consp type-form) (eq (car type-form) 'quote)
       (symbolp (cadr type-form)) (cadr type-form)
       (not *cross-compiling*)
       (cadr type-form)))

(defun struct-slot-ref-owner (expr)
  "For an EXPR STRUCT-SLOT-REF accepts, the structure whose accessor it is, or NIL."
  (%struct-owner-name
   (if (eq (car expr) '%struct-ref)
       (fourth expr)
       (let ((o (and (boundp '*struct-accessor-owners*)
                     (gethash (car expr) *struct-accessor-owners*))))
         (and o (list 'quote o))))))

(defun %raw-struct-call (method owner)
  "The call of the raw slot accessor METHOD on a structure of OWNER: its K
   variant, with OWNER's representation mask, when an instance may keep its raw
   slots in fields."
  (let ((mask (and owner (%struct-known-mask owner))))
    (if (and mask (logtest mask #x60))
        `((:ldc-i4 ,mask) (:call ,(concatenate 'string method "K")))
        `((:call ,method)))))

(defun struct-slot-ref-type (expr)
  "For an EXPR STRUCT-SLOT-REF accepts, the structure name its object is
   checked against, or NIL."
  (%struct-check-name
   (if (eq (car expr) '%struct-ref)
       (fourth expr)
       (let ((o (and (boundp '*struct-accessor-owners*)
                     (gethash (car expr) *struct-accessor-owners*))))
         (and o (list 'quote o))))))

(defun %compile-struct-read (obj idx type)
  "A boxed read of the slot at the packed index IDX of OBJ, checking OBJ is a
   TYPE structure when TYPE."
  `(,@(let ((*in-tail-position* nil) (*in-mv-context* nil))
        (compile-expr obj))
    (:ldc-i4 ,idx)
    ,@(if type
          (let ((mask (%struct-known-mask type)))
            (if mask
                `(,@(compile-quoted type) (:ldc-i4 ,mask)
                  (:call "Runtime.StructRefITMasked"))
                `(,@(compile-quoted type) (:call "Runtime.StructRefIT"))))
          '((:call "Runtime.StructRefI")))))

(defun compile-struct-object (obj type)
  "OBJ compiled for a slot access, checked to be a TYPE structure when TYPE."
  `(,@(let ((*in-tail-position* nil) (*in-mv-context* nil))
        (compile-expr obj))
    ,@(when type
        (let ((mask (%struct-known-mask type)))
          (if mask
              `(,@(compile-quoted type) (:ldc-i4 ,mask)
                (:call "Runtime.StructOfMasked"))
              `(,@(compile-quoted type) (:call "Runtime.StructOf")))))))

(defun %strip-the (expr)
  "EXPR with any THE wrappers removed. A THE says what the value is, not how it
   is produced, so the form underneath is the one to identify."
  (loop while (and (consp expr) (eq (car expr) 'the) (= (length expr) 3))
        do (setq expr (caddr expr)))
  expr)

(defun struct-slot-read-emitted-p (expr code)
  "True when EXPR names a structure slot read AND the code just emitted for it
   is that read: CODE ends in the Runtime.StructRefI that fetches the slot.

   A slot read is single-valued by construction, so the Runtime.UnwrapMv a
   caller would append to CODE can only be a no-op. A slot holds an ordinary
   value: every store into one evaluates its value in a single-value position,
   which is the same reason CAR and AREF are already taken as single-valued.

   Both halves are required. The name alone does not settle it: a macro, a
   compiler macro, an INLINE proclamation or a local FLET binding of the
   accessor name is compiled in place of the slot read and may answer anything
   at all, and a slot read in a fixnum or double context is lowered to a
   different instruction entirely. Asking what was emitted rather than
   predicting it from the source form keeps the two in step by construction.
   The name is tested first so that the walk to the end of CODE only runs for
   the handful of forms that could pass. THE wrappers are stepped through:
   (THE SIMPLE-STRING (ACC S)) is the same read, and the emitted code decides
   whether it still ends in one."
  (and (struct-slot-ref (%strip-the expr))
       (let ((tail (car (last code))))
         (and (consp tail)
              (eq (car tail) :call)
              (member (cadr tail) '("Runtime.StructRefI" "Runtime.StructRefIT"
                                    "Runtime.StructRefITMasked")
                      :test #'equal)))))

(defun code-ends-unwrapped-p (code)
  "True when CODE ends in a Runtime.UnwrapMv, so its value is already a single
   value: a LET or PROGN whose last form was compiled in this same position."
  (let ((tail (code-last-instr code)))
    (and (consp tail)
         (eq (car tail) :call)
         (equal (cadr tail) "Runtime.UnwrapMv")
         (null (cddr tail)))))

(defun %struct-backing-load (entry)
  (if (struct-backing-inline-count entry) '(:call "Runtime.RawInlineAt") '(:ldelem-i8)))

(defun %struct-backing-store (entry)
  (if (struct-backing-inline-count entry) '(:call "Runtime.RawInlineSet") '(:stelem-i8)))

(defun %struct-backing-read (hit obj packed &optional type)
  "A raw slot read at a constant position against OBJ's hoisted raw array, with
   the arm that runs when there is no such array.

   HIT is what STRUCT-BACKING-ENTRY answered: the binding entry and the slot's
   (POSITION . KIND). The fast arm is a bare ldelem; the null arm is exactly
   the call this replaces, which is what keeps every answer and every error the
   same for an object that could not be hoisted. Both arms leave the same raw
   value, an int64 or, for a double slot, an r8."
  (let* ((back (struct-backing-slot (car hit)))
         (pos (cadr hit))
         (kind (cddr hit))
         (fall (gen-label "SBFALL"))
         (done (gen-label "SBDONE")))
    (when (struct-backing-known-p (car hit))
      (return-from %struct-backing-read
        `((:ldloc ,back)
          (:ldc-i4 ,pos)
          ,(%struct-backing-load (car hit))
          ,@(case kind
              (1 '((:call "Runtime.RawBitsToDouble")))
              (2 '((:call "Runtime.RawBitsToSingle")))))))
    `((:ldloc ,back)
      (:brfalse ,fall)
      (:ldloc ,back)
      (:ldc-i4 ,pos)
      ,(%struct-backing-load (car hit))
      ,@(case kind
          (1 '((:call "Runtime.RawBitsToDouble")))
          (2 '((:call "Runtime.RawBitsToSingle"))))
      (:br ,done)
      (:label ,fall)
      ,@(compile-struct-object obj type)
      (:ldc-i4 ,packed)
      ,@(%raw-struct-call (case kind
                            (1 "Runtime.StructRefD")
                            (2 "Runtime.StructRefF")
                            (t "Runtime.StructRefL"))
                          (struct-backing-type (car hit)))
      (:label ,done))))

(defun %struct-backing-write (hit obj packed val-instrs &optional type)
  "A raw slot store at a constant position against OBJ's hoisted raw array,
   leaving the stored raw value on the stack for the caller to box.

   VAL-INSTRS must leave the value already lowered to the slot's raw
   representation. It is evaluated once, into a temporary, ahead of the branch:
   both arms need it, and a store must not evaluate its value twice."
  (let* ((back (struct-backing-slot (car hit)))
         (pos (cadr hit))
         (kind (cddr hit))
         (vtmp (gen-local "SBV"))
         (fall (gen-label "SBFALL"))
         (done (gen-label "SBDONE")))
    (when (struct-backing-known-p (car hit))
      (return-from %struct-backing-write
        `((:declare-local ,vtmp ,(case kind (1 "Double") (2 "Single") (t "Int64")))
          ,@val-instrs
          (:stloc ,vtmp)
          (:ldloc ,back)
          (:ldc-i4 ,pos)
          (:ldloc ,vtmp)
          ,@(case kind
              (1 '((:call "Runtime.RawDoubleToBits")))
              (2 '((:call "Runtime.RawSingleToBits"))))
          ,(%struct-backing-store (car hit))
          (:ldloc ,vtmp))))
    `((:declare-local ,vtmp ,(case kind (1 "Double") (2 "Single") (t "Int64")))
      ,@val-instrs
      (:stloc ,vtmp)
      (:ldloc ,back)
      (:brfalse ,fall)
      (:ldloc ,back)
      (:ldc-i4 ,pos)
      (:ldloc ,vtmp)
      ,@(case kind
          (1 '((:call "Runtime.RawDoubleToBits")))
          (2 '((:call "Runtime.RawSingleToBits"))))
      ,(%struct-backing-store (car hit))
      (:br ,done)
      (:label ,fall)
      ,@(compile-struct-object obj type)
      (:ldc-i4 ,packed)
      (:ldloc ,vtmp)
      ,@(%raw-struct-call (case kind
                            (1 "Runtime.StructSetD")
                            (2 "Runtime.StructSetF")
                            (t "Runtime.StructSetL"))
                          (struct-backing-type (car hit)))
      (:pop)
      (:label ,done)
      (:ldloc ,vtmp))))

(defun compile-struct-slot-as-long (obj idx &optional type owner)
  "Emit a structure slot read as a raw int64 (Runtime.StructRefL). Reached only
   from COMPILE-AS-LONG, i.e. where the context already reads the slot as a
   fixnum; a slot holding something else fails the same cast it fails today.

   When OBJ is a local whose raw slot array was hoisted at its binding, the
   call becomes a bare element load against that array."
  (let ((hit (struct-backing-entry obj idx type)))
    (if (and hit (eql (cddr hit) 0))
        (%struct-backing-read hit obj idx type)
        (let ((mask (and type (%struct-known-mask type)))
              (omask (and (or owner type) (%struct-known-mask (or owner type)))))
          (if (and mask omask (= mask omask) (logtest mask #x60))
              ;; One call for the type test and the read (see Runtime.StructRefLKT).
              `(,@(let ((*in-tail-position* nil) (*in-mv-context* nil))
                    (compile-expr obj))
                (:ldc-i4 ,idx)
                ,@(compile-quoted type) (:ldc-i4 ,mask)
                (:call "Runtime.StructRefLKT"))
              `(,@(compile-struct-object obj type)
                (:ldc-i4 ,idx)
                ,@(%raw-struct-call "Runtime.StructRefL" (or owner type))))))))

(defun compile-progn-boolean-tail (forms label branch-on-true)
  "FORMS as statements except the last, which is compiled as a branch to LABEL.
   The shape a binding form's body takes when the binding form itself sits in a
   test position: the value of the body is never built, only branched on."
  (if (null forms)
      ;; An empty body is NIL, which is false.
      (if branch-on-true '() `((:br ,label)))
      `(,@(let ((*in-tail-position* nil) (*in-mv-context* nil))
            (%compile-statements (butlast forms)))
        ,@(compile-boolean-branch (car (last forms)) label branch-on-true))))

(defun compile-progn-long-tail (forms)
  "FORMS as statements except the last, whose value is left as a raw int64.
   The shape a binding form's body takes when the binding form itself is wanted
   as an int64 (COMPILE-AS-LONG-STRUCTURED): the value of the body is never
   boxed. The caller has established that the value is an integer that fits
   int64; a last form the typed paths cannot see into is compiled as a value and
   unboxed, as COMPILE-AS-LONG does for any form it has no clause for."
  (let ((*in-tail-position* nil) (*in-mv-context* nil))
    `(,@(%compile-statements (butlast forms))
      ,@(compile-long-tail-form (car (last forms))))))

(defun compile-long-tail-form (x)
  "X compiled leaving a raw int64: natively when its value is known exactly
   (FIXNUM-EXACT-P), through COMPILE-AS-LONG-STRUCTURED when X is itself a
   binding form or an inline call, else as a value and unboxed."
  (let ((*in-tail-position* nil) (*in-mv-context* nil))
    (cond ((fixnum-exact-p x) (compile-as-long x))
          ((compile-as-long-structured x))
          ;; (if c a b): each arm is left raw too, so an inline body that ends in
          ;; a conditional does not box at the merge.
          ((and (consp x) (eq (car x) 'if) (= (length x) 4)
                (not (local-function-entry 'if)))
           (let ((else-label (gen-label "LTAILELSE"))
                 (end-label (gen-label "LTAILEND")))
             `(,@(compile-boolean-branch (cadr x) else-label nil)
               ,@(compile-long-tail-form (caddr x))
               (:br ,end-label)
               (:label ,else-label)
               ,@(compile-long-tail-form (cadddr x))
               (:label ,end-label))))
          ;; (cond (test form...) ... (t form...)) is the same chain of IFs.
          ((let ((chain (%cond-as-if-chain x)))
             (and chain (compile-long-tail-form chain))))
          (t `(,@(compile-expr x)
               ,@(if *slot-init-checked*
                     '((:call "Runtime.UnboxFixnumChecked"))
                     '((:unbox-fixnum))))))))

(defun %cond-as-if-chain (x)
  "(COND (T1 F1...) ... (T FN...)) as nested IFs and PROGNs, when every clause has a body
   and the last one is a T clause; else NIL."
  (and (consp x) (eq (car x) 'cond) (not (local-function-entry 'cond))
       (not (macrolet-shadowed-p 'cond))
       (consp (cdr x))
       (every (lambda (c) (and (consp c) (consp (cdr c)))) (cdr x))
       (let ((last (car (last (cdr x)))))
         (eq (car last) t))
       (labels ((chain (clauses)
                  (let ((c (car clauses)))
                    (if (null (cdr clauses))
                        (if (null (cddr c)) (cadr c) (cons 'progn (cdr c)))
                        (list 'if (car c)
                              (if (null (cddr c)) (cadr c) (cons 'progn (cdr c)))
                              (chain (cdr clauses)))))))
         (chain (cdr x)))))

(defun compile-as-long-structured (expr)
  "Instructions leaving EXPR's value as a raw int64 when EXPR is a binding form
   or an inline call whose value is wanted that way, else NIL. The caller has
   established that the value is an integer that fits int64 -- for an inline
   call, the function's declared return type.

   An inline call is a LET around a BLOCK (MAYBE-EXPAND-INLINE). Compiled as a
   value, the BLOCK's result is a boxed object, so (mod32+ a b) declared to
   return (UNSIGNED-BYTE 32) allocated a Fixnum for every call only for the
   caller to unbox it again. Here the same expansion is compiled with its last
   form left as an int64, the way COMPILE-BOOLEAN-BRANCH compiles it with its
   last form left as a branch, and under the same conditions: no SPECIAL
   binding in the LET, and no RETURN-FROM to the BLOCK (a macro that expands
   into one still finds the BLOCK: *TRANSPARENT-BLOCKS* aborts and the form is
   compiled as a value)."
  (let ((*in-tail-position* nil) (*in-mv-context* nil))
    (cond
      ((not (consp expr)) nil)
      ((and (member (car expr) '(let let*)) (consp (cdr expr)) (listp (cadr expr))
            (%boolean-branchable-let-p (cadr expr) (cddr expr)))
       (compile-let (cadr expr) (cddr expr) (eq (car expr) 'let*) :long))
      ;; A block RETURN-FROMs reach by name: the value is an int64 at every exit, so the
      ;; block's result is a raw Int64 local and a local RETURN-FROM stores into it.
      ((and (eq (car expr) 'block) (consp (cdr expr)) (symbolp (cadr expr)) (cadr expr) (cddr expr)
            (or (%block-opaque-p expr) (%block-returns-to-p (cadr expr) (cddr expr)))
            (%compile-block-long-returns expr)))
      ((and (eq (car expr) 'block) (consp (cdr expr)) (symbolp (cadr expr)) (cddr expr)
            (not (%block-opaque-p expr))
            (not (%block-returns-to-p (cadr expr) (cddr expr))))
       (let* ((name (cadr expr))
              (tag (list '#:transparent-block))
              (result (let ((*lexical-decl-frames* (%push-decl-frame :block (list name) nil))
                            (*transparent-blocks*
                              (cons (list* name tag (%block-identity name))
                                    *transparent-blocks*))
                            (*inlining-stack* (inline-guard-stack name)))
                        (catch tag
                          (compile-progn-long-tail (cddr expr))))))
         (if (eq result :transparent-block-aborted)
             (progn (%note-block-opaque expr)
                    ;; a macro in the body expanded into a RETURN-FROM to this block
                    (or (%compile-block-long-returns expr)
                        `(,@(compile-expr expr) (:unbox-fixnum))))
             result)))
      ((and (eq (car expr) 'progn) (cdr expr))
       (compile-progn-long-tail (cdr expr)))
      ;; An inline body recorded with the MACROLETs around its DEFUN.
      ((and (eq (car expr) 'macrolet) (consp (cdr expr)) (listp (cadr expr)) (cddr expr))
       (compile-macrolet (cadr expr) (cddr expr) #'compile-progn-long-tail))
      ((and (symbolp (car expr)) (car expr)
            (gethash (car expr) *inline-defs*)
            (not (special-operator-name-p (car expr)))
            (not (gethash (car expr) *compile-form-handlers*))
            (not (local-function-entry (car expr)))
            (not (macrolet-shadowed-p (car expr)))
            (not (find-macro-expander (car expr)))
            (not (maybe-expand-compiler-macro (car expr) expr)))
       ;; The recursion guard is pushed by the expansion's BLOCK
       ;; (INLINE-GUARD-STACK).
       (let ((inl (maybe-expand-inline (car expr) expr)))
         (and inl
              (let ((*at-toplevel* nil))
                (compile-long-tail-form inl)))))
      (t nil))))

;; An inline call whose value is an (unsigned-byte 64) built inside its body
;; (ironclad's UB64REF/LE: two 32-bit reads deposited into one word) cannot be
;; planned through by the 64-bit lane, whose operands are evaluated ahead of
;; the expression, outside the body's bindings. Compiled as a value, the word
;; is boxed (a bignum at or above 2^63) for the lane to take apart again.
;; COMPILE-AS-U64-STRUCTURED compiles the expansion with its last form left as
;; the word's bits instead, when that form is exact in the lane in the body's
;; own scope. Anything else aborts, and the call is compiled as a value.

(defun compile-progn-u64-tail (forms tag)
  "FORMS as statements except the last, whose value is left as the bits of an
   (unsigned-byte 64), an int64. Throws to TAG when the last form is not known
   to be one."
  (let ((*in-tail-position* nil) (*in-mv-context* nil))
    `(,@(%compile-statements (butlast forms))
      ,@(compile-u64-tail-form (car (last forms)) tag))))

(defun compile-u64-tail-form (x tag)
  (let ((*in-tail-position* nil) (*in-mv-context* nil)
        (*u64-structured-nontail* nil))
    (cond
      ((numeric-array-aref-u64-p x)
       (compile-u64-aref-bits (cadr x) (cddr x)))
      ((and (symbolp x) (u64-native-local-p x))
       `((:ldloc ,(u64-native-local-p x))))
      ((let ((ow (octet-word-ref-info x))) (and ow (= (fourth ow) 8)))
       (compile-octet-word-bits (octet-word-ref-info x)))
      ((and (fixnum-exact-p x)
            (let ((r (expr-int-range x))) (and r (>= (car r) 0))))
       (compile-as-long x))
      ((%u64-structured-candidate-p x)
       (%compile-as-u64-structured x tag))
      (t
       ;; Exact in the lane, with no operand that has to be checked: no path
       ;; can leave [0, 2^64) or need the generic arithmetic.
       (let* ((*u64-leaves* nil)
              (plan (u64-plan-compound x :exact)))
         (if (and plan
                  (not (eq (car plan) :leaf))
                  (notany #'%u64-guarded-leaf-p *u64-leaves*))
             (%u64-alias-leaf-copies
              `(,@(%u64-leaf-code (reverse *u64-leaves*))
                ,@(%u64-fast plan))
              (reverse *u64-leaves*))
             (throw tag nil)))))))

(defun %u64-structured-candidate-p (expr)
  (and (consp expr)
       (or (and (member (car expr) '(let let*)) (consp (cdr expr)) (listp (cadr expr))
                (%boolean-branchable-let-p (cadr expr) (cddr expr)))
           (and (eq (car expr) 'block) (consp (cdr expr)) (symbolp (cadr expr)) (cddr expr)
                (not (%block-returns-to-p (cadr expr) (cddr expr))))
           (and (eq (car expr) 'progn) (cdr expr))
           (and (eq (car expr) 'symbol-macrolet) (consp (cdr expr)) (listp (cadr expr))
                (cddr expr))
           (%u64-inline-call-p expr))))

(defun %u64-local-inline-call-p (expr)
  "True when EXPR calls a local function that is substituted at this call."
  (let ((op (car expr)))
    (and (symbolp op) op
         (nth 5 (local-function-entry op))
         (let ((*local-inline-probe* t))
           (and (maybe-expand-local-inline op expr) t)))))

(defun %u64-inline-call-p (expr)
  (let ((op (car expr)))
    (and (symbolp op) op
         (or (%u64-local-inline-call-p expr)
             (and (gethash op *inline-defs*)
                  (not (special-operator-name-p op))
                  (not (gethash op *compile-form-handlers*))
                  (not (local-function-entry op))
                  (not (macrolet-shadowed-p op))
                  (not (find-macro-expander op))
                  (not (maybe-expand-compiler-macro op expr)))))))

(defun %compile-as-u64-structured (expr tag)
  (let ((*in-tail-position* nil) (*in-mv-context* nil)
        (*u64-structured-nontail* *u64-structured-probing*))
    (case (car expr)
      ((let let*)
       (compile-let (cadr expr) (cddr expr) (eq (car expr) 'let*)
                    (lambda (real-body) (compile-progn-u64-tail real-body tag))))
      (block
       (let* ((name (cadr expr))
              (btag (list '#:transparent-block))
              (result (let ((*lexical-decl-frames* (%push-decl-frame :block (list name) nil))
                            (*transparent-blocks*
                              (cons (list* name btag (%block-identity name))
                                    *transparent-blocks*))
                            (*inlining-stack* (inline-guard-stack name)))
                        (catch btag
                          (compile-progn-u64-tail (cddr expr) tag)))))
         (if (eq result :transparent-block-aborted)
             (throw tag nil)
             result)))
      (progn (compile-progn-u64-tail (cdr expr) tag))
      (symbol-macrolet
       (compile-symbol-macrolet (cadr expr) (cddr expr)
                                (lambda (body) (compile-progn-u64-tail body tag))))
      (t (let ((inl (if (local-function-entry (car expr))
                        (maybe-expand-local-inline (car expr) expr)
                        (maybe-expand-inline (car expr) expr))))
           (if inl
               (let ((*at-toplevel* nil))
                 (compile-u64-tail-form inl tag))
               (throw tag nil)))))))

(defun compile-as-u64-structured (expr)
  "Instructions leaving the value of EXPR, an inline call, as the bits of an
   (unsigned-byte 64) when its expansion computes one exactly; else NIL. The
   code compiled before an abort is dropped, as for a transparent BLOCK."
  (and (consp expr)
       (%u64-inline-call-p expr)
       (flet ((try (probing)
                (let ((tag (list '#:u64-structured))
                      (*u64-structured-probing* probing))
                  (catch tag
                    (%compile-as-u64-structured expr tag)))))
         ;; Most expansions do not end in a word. Find that out first without
         ;; trying the operands before the last form as structured ones, and
         ;; compile the expansion again only when it does and the probe passed
         ;; over such an operand. Inside another probe only the answer counts.
         (if *u64-structured-probing*
             (try t)
             (let* ((*u64-structured-skipped* nil)
                    (code (try t)))
               (cond ((null code) nil)
                     (*u64-structured-skipped* (try nil))
                     (t code)))))))

(defun %boolean-branchable-let-p (bindings body)
  "True when a LET/LET* in a test position may have its body branched on
   directly instead of producing a value.

   Refused for a SPECIAL binding: that one needs the dynamic stack and the
   try/finally that pops it, and a branch leaving the body from inside the
   protected region is a different shape than this emits. Refused for an empty
   body, which has nothing to branch on."
  (and body
       (every (lambda (b)
                (let ((name (if (consp b) (car b) b)))
                  (and (symbolp name) name (not (global-special-p name)))))
              bindings)
       (notany (lambda (f)
                 (and (consp f) (eq (car f) 'declare)
                      (some (lambda (d) (and (consp d) (eq (car d) 'special)))
                            (cdr f))))
               body)))

;; Whether evaluating FORMS can leave a block named NAME by a RETURN-FROM. A
;; decision that drops a BLOCK, or takes its value or type from the form at its
;; end, asks this. The forms are macroexpanded, and whatever cannot be followed
;; counts as an exit. (%BLOCK-RETURNS-TO-P reads the source only; it serves the
;; callers that find a hidden RETURN-FROM while compiling and start over.)
(defun %may-exit-block-p (name forms)
  (labels ((any (list depth)
             (loop
               (cond ((null list) (return nil))
                     ((atom list) (return (walk list depth)))
                     ((walk (car list) depth) (return t))
                     (t (setq list (cdr list))))))
           (lambdas (lambda-list body depth)
             (or (any body depth)
                 (and (consp lambda-list)
                      (some (lambda (p) (and (consp p) (any (cdr p) depth))) lambda-list))))
           (expansion (x op depth)
             (let ((expander (find-macro-expander op)))
               (let ((e (if (%global-macro-takes-environment-p op expander)
                            (%walker-macroexpand-env x expander :none)
                            (%walker-macroexpand x expander :none))))
                 (or (null e) (eq e x) (walk e (1+ depth))))))
           (walk (x depth)
             (cond
               ((symbolp x) (and x (%symbol-macro-name-p x) t))
               ((atom x) nil)
               ((> depth 60) t)
               (t
                (let ((op (car x)))
                  (cond
                    ((consp op) (any x (1+ depth)))
                    ((not (symbolp op)) t)
                    ((member op '(quote go declare loop-finish)) nil)
                    ((eq op 'return-from)
                     (or (eq (cadr x) name) (any (cddr x) (1+ depth))))
                    ((eq op 'function)
                     (let ((f (cadr x)))
                       (and (consp f)
                            (eq (car f) 'lambda)
                            (lambdas (cadr f) (cddr f) (1+ depth)))))
                    ((eq op 'the) (any (cddr x) (1+ depth)))
                    ((eq op 'block) (any (cddr x) (1+ depth)))
                    ((member op '(let let*))
                     (or (some (lambda (b) (and (consp b) (any (cdr b) (1+ depth)))) (cadr x))
                         (any (cddr x) (1+ depth))))
                    ((eq op 'tagbody)
                     (some (lambda (s) (and (consp s) (walk s (1+ depth)))) (cdr x)))
                    ((member op '(flet labels))
                     (or (some (lambda (d)
                                 (or (and (symbolp (car d)) (find-macro-expander (car d)))
                                     (lambdas (cadr d) (cddr d) (1+ depth))))
                               (cadr x))
                         (any (cddr x) (1+ depth))))
                    ((member op '(macrolet symbol-macrolet)) t)
                    ((special-operator-name-p op) (any (cdr x) (1+ depth)))
                    ((macrolet-shadowed-p op) t)
                    ((local-function-entry op) (any (cdr x) (1+ depth)))
                    ((find-macro-expander op) (expansion x op depth))
                    ((member op '(when unless and or)) (any (cdr x) (1+ depth)))
                    ((eq op 'cond)
                     (some (lambda (clause) (any clause (1+ depth))) (cdr x)))
                    ((and (eq (symbol-package op) (find-package "COMMON-LISP"))
                          (macro-function op))
                     t)
                    (t
                     (let ((e (maybe-expand-compiler-macro op x)))
                       (or (and e (walk e (1+ depth)))
                           (any (cdr x) (1+ depth)))))))))))
    (any forms 0)))

(defun %block-returns-to-p (name forms)
  "True when FORMS contain a RETURN-FROM naming NAME. Conservative: a nested
   BLOCK of the same name shadows the outer one, but this does not model that --
   a hit anywhere refuses the transparent treatment, which only costs speed."
  (let ((hit nil))
    (labels ((walk (x)
               (when (and (consp x) (not hit))
                 (cond
                   ((eq (car x) 'quote))
                   ((and (eq (car x) 'return-from) (eq (cadr x) name))
                    (setf hit t))
                   (t (walk (car x)) (walk (cdr x)))))))
      (walk forms))
    hit))

;; A BLOCK in a test position is compiled without its binding when no
;; RETURN-FROM naming it is visible in the source (%BLOCK-RETURNS-TO-P). A
;; macro can still expand into one: (RETURN X) is (RETURN-FROM NIL X). Each
;; entry here is (NAME TAG . OUTER), OUTER being the %BLOCK-IDENTITY of NAME
;; where the BLOCK was dropped. A RETURN-FROM that still resolves to OUTER was
;; aimed at the dropped block; it throws to TAG and the BLOCK is compiled with
;; its binding.
(defvar *transparent-blocks* nil)

;; A BLOCK form whose transparent compile was abandoned (a macro expanded into
;; a RETURN-FROM to it) is compiled with its binding from then on. Without
;; this every enclosing transparent block redid the attempt as well: a body
;; nesting n such blocks (a TRIVIA MATCH* clause) took 2^n compiles.
(defvar *opaque-block-forms* (make-hash-table :test 'eq :weakness :key :synchronized t))

(defun %block-opaque-p (form) (gethash form *opaque-block-forms*))

(defun %note-block-opaque (form)
  (setf (gethash form *opaque-block-forms*) t)
  :transparent-block-aborted)

(defun %block-identity (name)
  "What identifies the block NAME resolves to here, or NIL for none: its
   needs-catch cell. Not the entry or its tag key: a closure rebuilds the
   entries it inherits under its own keys, and keeps only that cell."
  (nth 6 (assoc name (cstate-block-tags))))

(defun %transparent-block-check (name)
  (let ((hit (assoc name *transparent-blocks* :test #'eq)))
    (when (and hit (eq (cddr hit) (%block-identity name)))
      (throw (cadr hit) :transparent-block-aborted))))

(defun %truth-test-instrs (expr)
  "EXPR's value and the test of it for not being NIL. A lexical variable never
   holds a multiple-values return, and neither does a value that has been through
   UnwrapMv, so their test is the reference comparison."
  (let* ((code (let ((*in-tail-position* nil) (*in-mv-context* nil)) (compile-expr expr)))
         ;; Nothing in CODE can publish values or read them: a local, or element and special-variable
         ;; reads and arithmetic (%MV-NEUTRAL-INSTRS-P). Its value is then a single value, the test is the
         ;; reference comparison, and the channel is as it was: no reset to follow.
         (neutral (or (%plain-local-load-p expr code) (%mv-neutral-instrs-p code))))
    (values
     `(,@code
       ,(if (or neutral (code-ends-unwrapped-p code))
            '(:call "Runtime.IsNotNil")
            '(:call "Runtime.IsTruthy")))
     neutral)))

(defun %boolean-branch-default (expr label branch-on-true)
  "EXPR's value, asked IsTruthy, then the branch."
  (multiple-value-bind (test neutral) (%truth-test-instrs expr)
    `(,@test
      ,@(unless neutral '((:call "MultipleValues.Reset")))
      (,(if branch-on-true :brtrue :brfalse) ,label))))

(defun %test-value-form (expr)
  "EXPR without the wrappers a test can branch through: those of
   STRIP-VALUE-WRAPPERS other than LOCALLY, and (THE TYPE X)."
  (loop
    (let ((s (strip-value-wrappers expr nil)))
      (cond ((not (eq s expr)) (setq expr s))
            ((and (consp expr) (eq (car expr) 'the) (consp (cdr expr)) (consp (cddr expr))
                  (null (cdddr expr))
                  ;; SAFETY 3 checks what THE asserts, so the check stays in the way.
                  (not (and (compiling-at-safety-3-p) (not (member (cadr expr) '(t *))))))
             (setq expr (caddr expr)))
            (t (return expr))))))

(defun %boolean-branch-macro-p (expr)
  "True when EXPR is a call of a macro the compiler has no handler for, which a
   test position can branch on the expansion of."
  (and (consp expr) (symbolp (car expr)) (car expr)
       (not (gethash (car expr) *compile-form-handlers*))
       (find-macro-expander (car expr))
       (or (not (local-function-entry (car expr)))
           (%lexical-macro-p (car expr)))))

(defun %boolean-branchable-control-p (expr)
  "True when EXPR is an IF, WHEN, UNLESS, COND or PROGN that a test position can
   branch through, compiling each arm as a test instead of building the value."
  (and (consp expr) (symbolp (car expr))
       (case (car expr)
         (if (and (consp (cdr expr)) (consp (cddr expr))
                  (listp (cdddr expr)) (null (cddddr expr))))
         ((when unless) (and (consp (cdr expr)) (listp (cddr expr))))
         (cond (and (listp (cdr expr)) (every #'consp (cdr expr))))
         (progn (listp (cdr expr)))
         (t nil))
       (not (local-function-entry (car expr)))))

(defun %control-boolean-branch (expr label branch-on-true)
  (flet ((if-branch (test then else)
           (multiple-value-setq (then else) (%typep-narrow-if-arms test then else))
           (let ((else-label (gen-label "BIFELSE"))
                 (done (gen-label "BIFEND")))
             `(,@(compile-boolean-branch test else-label nil)
               ,@(compile-boolean-branch then label branch-on-true)
               (:br ,done)
               (:label ,else-label)
               ,@(compile-boolean-branch else label branch-on-true)
               (:label ,done)))))
    (ecase (car expr)
      (if (if-branch (cadr expr) (caddr expr) (cadddr expr)))
      (when (if-branch (cadr expr) `(progn ,@(cddr expr)) nil))
      (unless (if-branch (cadr expr) nil `(progn ,@(cddr expr))))
      (progn (compile-progn-boolean-tail (cdr expr) label branch-on-true))
      (cond
        (let ((clauses (cdr expr)))
          (cond ((null clauses) (compile-boolean-branch nil label branch-on-true))
                ((null (cdar clauses))
                 (compile-boolean-branch `(or ,(caar clauses) (cond ,@(cdr clauses)))
                                         label branch-on-true))
                (t (if-branch (caar clauses) `(progn ,@(cdar clauses))
                              `(cond ,@(cdr clauses))))))))))

(defun %integer-spec-inclusive (spec)
  "SPEC, an (INTEGER lo hi) whose bounds may be exclusive, (INTEGER 0 (1000)) or (INTEGER (0) *), as the
   same set with inclusive integer bounds, (INTEGER 0 999); any other SPEC, and a spec with a bound
   that is no integer, is returned as it is."
  (if (and (consp spec) (eq (car spec) 'integer) (listp (cdr spec)) (null (cdr (last (cdr spec))))
           (<= (length (cdr spec)) 2)
           (some #'consp (cdr spec)))
      (let ((lo (if (cdr spec) (cadr spec) '*))
            (hi (if (cddr spec) (caddr spec) '*)))
        (flet ((bound (b delta)
                 (cond ((integerp b) b)
                       ((eq b '*) b)
                       ((and (consp b) (null (cdr b)) (integerp (car b))) (+ (car b) delta))
                       (t :bad))))
          (let ((l (bound lo 1)) (h (bound hi -1)))
            (if (or (eq l :bad) (eq h :bad)) spec (list 'integer l h)))))
      spec))

(defun %typep-int64-range (spec)
  "(LO . HI) when the compound type SPEC names a set of integers that all lie in
   the range of a fixnum object, else NIL."
  (setf spec (%integer-spec-inclusive spec))
  (and (consp spec) (member (car spec) '(integer unsigned-byte signed-byte mod))
       ;; Only the well-formed shapes: (INTEGER [lo [hi]]) with each bound an integer or *, and
       ;; (UNSIGNED-BYTE [n]) / (SIGNED-BYTE [n]) / (MOD n) with an integer n. Anything else
       ;; ((INTEGER 1 2 3), (INTEGER 1.5 7), (INTEGER (1) 5)) is left to the general TYPEP,
       ;; which reports it.
       (let ((args (cdr spec)))
         (and (listp args) (null (cdr (last args)))
              (every (lambda (a) (or (integerp a) (eq a '*))) args)
              (ecase (car spec)
                (integer (<= (length args) 2))
                ((unsigned-byte signed-byte) (and (<= (length args) 1) (not (eq (car args) '*))))
                (mod (and (= (length args) 1) (integerp (car args)))))))
       (let ((r (ignore-errors (declared-integer-range spec))))
         (and r (integerp (car r)) (integerp (cdr r))
              (<= (car r) (cdr r))
              (range-fits-int64-p r)
              r))))

(defun compile-fixnum-range-test (x range)
  "The Runtime.IsFixnumInRange test of X against RANGE = (LO . HI), as a bool.
   An X that is already a raw int64 is compared as one: decided now when its own
   range lies inside RANGE, else one unsigned comparison of X - LO."
  (when (and (not *cross-compiling*) (fixnum-exact-p x))
    (let ((xr (expr-int-range x)))
      (return-from compile-fixnum-range-test
        (if (and xr (<= (car range) (car xr)) (<= (cdr xr) (cdr range)))
            `((:ldc-i4 1))
            `(,@(compile-as-long x)
              (:ldc-i8 ,(car range)) (:sub)
              ;; The width as the unsigned 64-bit pattern: a range wider than int64 holds (INTEGER * 5)
              ;; is a negative IL constant that CGT.UN reads as its unsigned value.
              (:ldc-i8 ,(let ((w (- (cdr range) (car range))))
                          (if (> w 9223372036854775807) (- w 18446744073709551616) w)))
              (:cgt-un)
              (:ldc-i4 0) (:ceq))))))
  `(,@(let ((*in-tail-position* nil) (*in-mv-context* nil)) (compile-expr x))
    (:ldc-i8 ,(car range)) (:ldc-i8 ,(cdr range))
    (:call "Runtime.IsFixnumInRange")))
(defun %sum-cmp-operand-p (e)
  "A fixnum variable or an integer literal inside int64: an operand that can be
   read in any order, any number of times, with no effect."
  (or (typep e '(signed-byte 64))
      (and (symbolp e) e (not (eq e t)) (not (keywordp e))
           (fixnum-exact-p e))))

(defun %sum-of (e)
  "(A B SUBTRACT-P) when E is (+ A B), (- A B), (1+ A) or (1- A) on operands
   %SUM-CMP-OPERAND-P accepts and the result is not itself provably a fixnum."
  (and (consp e) (symbolp (car e)) (listp (cdr e))
       (not (local-function-entry (car e)))
       (let ((r (case (car e)
                  (+ (and (= (length e) 3) (list (second e) (third e) nil)))
                  (- (and (= (length e) 3) (list (second e) (third e) t)))
                  (1+ (and (= (length e) 2) (list (second e) 1 nil)))
                  (1- (and (= (length e) 2) (list (second e) 1 t)))
                  (t nil))))
         (and r
              (%sum-cmp-operand-p (first r)) (%sum-cmp-operand-p (second r))
              (not (and (integerp (first r)) (integerp (second r))))
              (not (fixnum-typed-p e))
              r))))

(defun %sum-cmp-plan (op args)
  "(A B C CODE) for the comparison (OP X Y) of ARGS when one side is a sum or
   difference of simple fixnum operands (see %SUM-OF) and the other a simple
   fixnum operand; CODE is Runtime.CmpSum's. Else NIL."
  (when (not *cross-compiling*)
    (let* ((x (first args)) (y (second args))
           (sx (%sum-of x)) (sy (and (not sx) (%sum-of y)))
           (codes '((< . 0) (<= . 1) (> . 2) (>= . 3) (= . 4) (/= . 5)))
           (swapped '((< . >) (<= . >=) (> . <) (>= . <=) (= . =) (/= . /=))))
      (cond ((and sx (%sum-cmp-operand-p y))
             (list (first sx) (second sx) y
                   (+ (cdr (assoc op codes)) (if (third sx) 8 0))))
            ((and sy (%sum-cmp-operand-p x))
             (list (first sy) (second sy) x
                   (+ (cdr (assoc (cdr (assoc op swapped)) codes)) (if (third sy) 8 0))))
            (t nil)))))

(defun compile-sum-cmp (plan)
  "Runtime.CmpSum of the three raw operands of PLAN, leaving a bool."
  (destructuring-bind (a b c code) plan
    `(,@(compile-as-long a) ,@(compile-as-long b) ,@(compile-as-long c)
      (:ldc-i4 ,code) (:call "Runtime.CmpSum"))))

(defparameter *boolean-valued-functions*
  '(< > <= >= = /= eq eql equal equalp not null atom consp listp symbolp numberp integerp characterp
    stringp functionp zerop plusp minusp evenp oddp char= char< char> char<= char>=)
  "Functions whose value is T or NIL, exactly, in dotcl (the regression test of this list checks it).")

(defun %boolean-valued-p (expr &optional (depth 0))
  "True when the value of EXPR is always T or NIL itself, never another true object: a call of one of
   *BOOLEAN-VALUED-FUNCTIONS*, an AND whose last form is, an OR / IF / COND-free tree of such forms, a LET /
   PROGN / BLOCK (nothing returns from it) ending in one, or a call of an inline function whose body does.
   Conservative: NIL when in doubt."
  (cond
    ((> depth 6) nil)
    ((or (eq expr t) (eq expr nil)) t)
    ((atom expr) nil)
    ((not (symbolp (car expr))) nil)
    (t
     (let ((op (car expr)))
       (cond
         ((or (local-function-entry op) (macrolet-shadowed-p op)
              (member op *notinline-functions* :test #'equal)) nil)
         ((member op *boolean-valued-functions*) t)
         ((eq op 'and) (or (null (cdr expr)) (%boolean-valued-p (car (last expr)) (1+ depth))))
         ((eq op 'or) (and (cdr expr) (every (lambda (f) (%boolean-valued-p f (1+ depth))) (cdr expr))))
         ((eq op 'if) (and (consp (cdr expr)) (consp (cddr expr)) (cdddr expr)
                           (%boolean-valued-p (caddr expr) (1+ depth))
                           (%boolean-valued-p (cadddr expr) (1+ depth))))
         ((eq op 'progn) (and (cdr expr) (%boolean-valued-p (car (last expr)) (1+ depth))))
         ((member op '(let let*))
          (and (consp (cdr expr)) (cddr expr)
               (let ((body (cddr expr)))
                 (loop while (and (consp (car body)) (eq (caar body) 'declare)) do (pop body))
                 (and body (%boolean-valued-p (car (last body)) (1+ depth))))))
         ((eq op 'block)
          (and (consp (cdr expr)) (cddr expr)
               (%boolean-valued-p (car (last expr)) (1+ depth))
               (not (%may-exit-block-p (cadr expr) (cddr expr)))))
         ((and (not *cross-compiling*) (gethash op *inline-defs*)
               (not (%global-notinline-p op)))
          (let* ((def (gethash op *inline-defs*)) (body (cdr def)))
            (loop while (and (consp (car body)) (eq (caar body) 'declare)) do (pop body))
            (and (= (length (car def)) (length (cdr expr)))
                 (not (member '&rest (car def))) (not (member '&optional (car def)))
                 (not (member '&key (car def)))
                 body (null (cdr body)) (consp (car body))
                 (not (eq op (car (car body))))
                 (%boolean-valued-p (car body) (1+ depth))
                 (not (%may-exit-block-p op body)))))
         (t nil))))))

(defun %setq-boolean-test-p (expr)
  "True when EXPR is (SETQ V TEST) with TEST's value always T or NIL itself (see %BOOLEAN-VALUED-P): a test
   position can then branch on TEST and store T or NIL on the arms."
  (and (consp expr) (eq (car expr) 'setq) (consp (cdr expr)) (consp (cddr expr)) (null (cdddr expr))
       (symbolp (cadr expr)) (cadr expr) (not (keywordp (cadr expr))) (not (eq (cadr expr) t))
       (not (nth-value 1 (lookup-symbol-macro (cadr expr))))
       (not (local-function-entry 'setq)) (not *cross-compiling*)
       (%boolean-valued-p (caddr expr))))

(defun compile-boolean-branch (expr label branch-on-true)
  "Compile expr as a boolean condition and emit a branch to label.
   If branch-on-true, branch when condition is true (brtrue).
   Otherwise, branch when condition is false (brfalse).
   Handles fused comparisons, (not x), nested (and ...) / (or ...) recursively."
  (let ((fused (compile-if-fused-comparison-p
                (setq expr (or (%typep-constant-rewrite expr)
                               (%nary-compare-rewrite expr)
                               (%member-literal-rewrite expr)
                               (%logbit-rewrite expr)
                               expr)))))
    (cond
      ;; A constant: the branch is decided now.
      ((or (eq expr t) (eq expr nil) (keywordp expr) (numberp expr) (characterp expr)
           (and (consp expr) (eq (car expr) 'quote) (consp (cdr expr)) (null (cddr expr))))
       (let ((true (if (consp expr) (not (null (cadr expr))) (not (null expr)))))
         (if (eq true branch-on-true) `((:br ,label)) '())))
      ;; Fused comparison: IsTrueXxx -> bool -> branch
      (fused
       `(,@(let ((*in-tail-position* nil))
             (ecase (first fused)
               (:binary (compile-binary-call (third fused) (second fused)))
               (:unary (compile-unary-call (third fused) (second fused)))
               (:fixnum-cmp (compile-fixnum-cmp (third fused) (second fused)))
               (:u64-cmp (compile-u64-cmp (third fused) (second fused)))
               (:u64w-cmp (compile-u64-word-cmp (third fused) (second fused)))
               (:char-cmp (compile-char-cmp (third fused) (second fused)))
               (:sym-eq (compile-sym-eq (third fused)))
               (:char-lit (compile-char-lit-test (third fused) (second fused)))
               (:ternary (compile-ternary-call (third fused) (second fused)))
               (:double-cmp (compile-double-cmp (third fused) (second fused)))
               (:fixnum-range (compile-fixnum-range-test (first (third fused)) (second fused)))
               (:sum-cmp (compile-sum-cmp (second fused)))
               (:struct-typep (compile-struct-typep (first (third fused)) (second fused)))))
         (,(if branch-on-true :brtrue :brfalse) ,label)))
      ;; (SETQ V TEST) of a test whose value is T or NIL itself: branch on the test and store T or NIL on
      ;; the arms, instead of building the object, storing it and asking IsTruthy about it
      ;; (LOOP ... THEREIS TEST expands to (WHEN (SETQ IT TEST) (RETURN IT))).
      ((%setq-boolean-test-p expr)
       (compile-boolean-branch
        `(if ,(caddr expr) (progn (setq ,(cadr expr) t) t) (progn (setq ,(cadr expr) nil) nil))
        label branch-on-true))
      ;; The value passed through unchanged: branch on it.
      ((%locally-wrapper-p expr)
       (let ((*lexical-decl-frames* (%push-decl-frame :locally nil (cdr expr))))
         (compile-boolean-branch (car (last expr)) label branch-on-true)))
      ((not (eq (%test-value-form expr) expr))
       (compile-boolean-branch (%test-value-form expr) label branch-on-true))
      ;; (not x) / (null x): negate direction and recurse
      ((and (consp expr)
            (symbolp (car expr))
            (member (car expr) '(not null))
            (= (length (cdr expr)) 1)
            (not (local-function-entry (car expr))))
       (compile-boolean-branch (cadr expr) label (not branch-on-true)))
      ;; A binding form in a test position. Without these the value of the body
      ;; is built as an object and then asked IsTruthy about, which is what an
      ;; inlined predicate turns every comparison into: the expansion is a LET
      ;; around a BLOCK, and the test context used to stop at the LET.
      ((and (consp expr) (member (car expr) '(let let*))
            (%boolean-branchable-let-p (cadr expr) (cddr expr)))
       (compile-let (cadr expr) (cddr expr) (eq (car expr) 'let*)
                    (cons label branch-on-true)))
      ;; A BLOCK nothing returns from is transparent here.
      ((and (consp expr) (eq (car expr) 'block) (cddr expr)
            (not (%block-opaque-p expr))
            (not (%block-returns-to-p (cadr expr) (cddr expr))))
       (let* ((name (cadr expr))
              (tag (list '#:transparent-block))
              (result (let ((*lexical-decl-frames* (%push-decl-frame :block (list name) nil))
                            (*transparent-blocks*
                              (cons (list* name tag (%block-identity name))
                                    *transparent-blocks*))
                            (*inlining-stack* (inline-guard-stack name)))
                        (catch tag
                          (compile-progn-boolean-tail (cddr expr) label branch-on-true)))))
         (if (eq result :transparent-block-aborted)
             (progn (%note-block-opaque expr)
                    (%boolean-branch-default expr label branch-on-true))
             result)))
      ;; A call to a predicate proclaimed INLINE. The substitution normally
      ;; happens inside COMPILE-EXPR, which is already past this decision, so
      ;; the expansion's comparisons were compiled as values however hard the
      ;; clauses above tried. Expanding here instead puts the LET and the BLOCK
      ;; the expansion is made of in front of those clauses.
      ((and (consp expr) (symbolp (car expr))
            (maybe-expand-inline (car expr) expr))
       ;; The expansion is taken once, here: the clause test above only asks
       ;; whether there is one. The recursion guard is pushed by the
       ;; expansion's BLOCK (INLINE-GUARD-STACK).
       (let ((inl (maybe-expand-inline (car expr) expr)))
         (let ((*at-toplevel* nil))
           (compile-boolean-branch inl label branch-on-true))))
      ((and (consp expr) (symbolp (car expr))
            (%same-file-inline-expansion (car expr) expr))
       (let ((inl (%same-file-inline-expansion (car expr) expr))
             (call (let ((*same-file-inline-declined* (cons expr *same-file-inline-declined*)))
                     (%boolean-branch-default expr label branch-on-true))))
         (if (not (%instrs-load-function-p call (car expr)))
             call
             (let ((else (gen-label "SFCALL"))
                   (done (gen-label "SFDONE")))
               (when *same-file-inline-cell* (incf (car *same-file-inline-cell*)))
               `(,@(let ((*in-tail-position* nil)) (%same-file-guard-instrs (car expr)))
                 (:brfalse ,else)
                 ,@(let ((*at-toplevel* nil)) (compile-boolean-branch inl label branch-on-true))
                 (:br ,done)
                 (:label ,else)
                 ,@call
                 (:label ,done))))))
      ;; IF and the forms that are IF underneath: each arm is itself a test.
      ((%boolean-branchable-control-p expr)
       (%control-boolean-branch expr label branch-on-true))
      ;; (and ...) in boolean context
      ((and (consp expr) (eq (car expr) 'and) (cdr expr))
       (if branch-on-true
           ;; branch-on-true: all must be true -> chain brfalse to fail, then br to label
           (let ((fail-label (gen-label "ANDFAIL")))
             `(,@(loop for sub in (cdr expr)
                       append (compile-boolean-branch sub fail-label nil))
               (:br ,label)
               (:label ,fail-label)))
           ;; branch-on-false: any false -> branch to label
           `(,@(loop for sub in (cdr expr)
                     append (compile-boolean-branch sub label nil)))))
      ;; (or ...) in boolean context
      ((and (consp expr) (eq (car expr) 'or) (cdr expr))
       (if branch-on-true
           ;; branch-on-true: any true -> branch to label
           `(,@(loop for sub in (cdr expr)
                     append (compile-boolean-branch sub label t)))
           ;; branch-on-false: all must be false -> chain brtrue to pass, then br to label
           (let ((pass-label (gen-label "ORPASS")))
             `(,@(loop for sub in (cdr expr)
                       append (compile-boolean-branch sub pass-label t))
               (:br ,label)
               (:label ,pass-label)))))
      ;; A macro call the compiler has no handler for: branch on its expansion,
      ;; which may be one of the shapes above ((AND X T) and the like).
      ((%boolean-branch-macro-p expr)
       (let ((expanded (%macroexpand-for-compile expr (find-macro-expander (car expr)))))
         (if (eq expanded expr)
             (%boolean-branch-default expr label branch-on-true)
             (compile-boolean-branch expanded label branch-on-true))))
      ;; Default: IsTruthy
      (t (%boolean-branch-default expr label branch-on-true)))))

(defvar *typep-narrow-off* nil)

;;; A TYPEP guard on a variable types the variable in the arm it proves it for:
;;; (if (typep m '(unsigned-byte 64)) THEN ELSE) takes THEN as
;;; (let ((m m)) (declare (type (unsigned-byte 64) m)) THEN), the form a declared
;;; variable has, so the arithmetic on M in THEN runs on a raw word. Only a guard
;;; read as it stands is used: the TEST itself, or a conjunct of an AND test (for THEN),
;;; or of a NOT of such a test (for ELSE). Under OR / NOT / anything else nothing is
;;; known, and nothing is done.

(defun %narrowable-type-spec-p (spec)
  "True for the TYPEP specifiers that give a variable an unboxed slot: FIXNUM, DOUBLE-FLOAT, BIT,
   (UNSIGNED-BYTE n) / (SIGNED-BYTE n) with n <= 64 and (INTEGER lo hi) inside [-2^63, 2^64)."
  (or (member spec '(fixnum double-float bit))
      (and (consp spec) (member (car spec) '(unsigned-byte signed-byte))
           (consp (cdr spec)) (null (cddr spec)) (integerp (cadr spec)) (<= 1 (cadr spec) 64))
      (and (consp spec) (eq (car spec) 'integer) (consp (cdr spec)) (consp (cddr spec))
           (null (cdddr spec)) (integerp (cadr spec)) (integerp (caddr spec))
           (<= (- (ash 1 63)) (cadr spec) (caddr spec) (1- (ash 1 64))))))

(defun %typep-guard-of (form)
  "(V . SPEC) when FORM is (TYPEP V 'SPEC) on a lexical variable V that a declaration can type: not a
   special variable, not a symbol macro, not a variable a closure assigns (a box), SPEC narrowable."
  (and (consp form) (eq (car form) 'typep) (consp (cdr form)) (consp (cddr form)) (null (cdddr form))
       (not (local-function-entry 'typep)) (not (macrolet-shadowed-p 'typep))
       (let ((v (cadr form)) (q (caddr form)))
         (and (symbolp v) v (not (eq v t)) (not (keywordp v))
              (consp q) (eq (car q) 'quote) (consp (cdr q)) (null (cddr q))
              (%narrowable-type-spec-p (cadr q))
              (lookup-local v)
              (not (global-special-p v))
              (not (assoc v *symbol-macros*))
              (not (boxed-var-p v))
              (cons v (cadr q))))))

(defun %typep-guard-conjuncts (test)
  (if (and (consp test) (eq (car test) 'and) (not (local-function-entry 'and))
           (not (macrolet-shadowed-p 'and)))
      (cdr test)
      (list test)))

(defun %typep-guarded-body (conjuncts body)
  "BODY wrapped in the typed rebinding of every variable a conjunct of CONJUNCTS guards, when nothing
   after that conjunct (the conjuncts that follow, BODY) assigns it; else BODY itself."
  (if (or *cross-compiling* (null body))
      body
      (let ((bindings '()) (seen '()))
        (loop for rest on conjuncts
              for g = (%typep-guard-of (car rest))
              when (and g (not (member (var-name (car g)) seen :test #'string=)))
                do (push (var-name (car g)) seen)
                   (unless (member (var-name (car g))
                                   (find-mutated-and-captured-vars (cons body (cdr rest))
                                                                   (list (var-name (car g))))
                                   :test #'string=)
                     (push g bindings)))
        (if bindings
            `(let ,(mapcar (lambda (g) (list (car g) (car g))) (reverse bindings))
               (declare ,@(mapcar (lambda (g) `(type ,(cdr g) ,(car g))) (reverse bindings)))
               ,body)
            body))))

(defun %typep-narrow-if-arms (test then else)
  "(values THEN ELSE) of (IF TEST THEN ELSE) with the arms the guards of TEST prove a type for typed."
  (if (or *cross-compiling* *typep-narrow-off*)
      (values then else)
      (let ((then2 (%typep-guarded-body (%typep-guard-conjuncts test) then))
            (else2 (if (and (consp test) (eq (car test) 'not) (consp (cdr test)) (null (cddr test))
                            (not (local-function-entry 'not))
                            ;; a COND's rest is the continuation COMPILE-COND recognises by identity
                            (not (and *cond-continuation* (consp else) (eq (car else) 'cond))))
                       (%typep-guarded-body (%typep-guard-conjuncts (cadr test)) else)
                       else)))
        (values then2 else2))))

(defun compile-if (args &optional for-effect)
  "Compile (IF test then [else]).
   FOR-EFFECT: the value is discarded, so compile each arm for effect too and
   emit nothing where a missing ELSE would have produced NIL. Otherwise both arms
   have to leave a value at the branch merge, and an arm that assigns to a
   native-slot variable boxes it to do so -- for a value nobody reads. A SETQ
   inside a WHEN in a loop body is where that costs the most."
  (multiple-value-bind (narrowed-then narrowed-else)
      (%typep-narrow-if-arms (first args) (second args) (third args))
    (setq args (list (first args) narrowed-then narrowed-else)))
  (let ((else-label (gen-label "ELSE"))
        (end-label (gen-label "END"))
        (cond-expr (let ((c (%test-value-form (first args))))
                     (or (%typep-constant-rewrite c) (%nary-compare-rewrite c)
                         (%member-literal-rewrite c) c)))
        (fused-method nil))
   (flet ((then-arm ()
            (if for-effect
                (let ((*in-tail-position* nil) (*in-mv-context* nil))
                  (compile-and-pop (second args)))
                (compile-expr (second args))))
          (else-arm ()
            (cond ((third args)
                   (if for-effect
                       (let ((*in-tail-position* nil) (*in-mv-context* nil))
                         (compile-and-pop (third args)))
                       (compile-expr (third args))))
                  (for-effect (quote ()))
                  (t (let ((*in-tail-position* nil)) (emit-nil))))))
    (macrolet ((arms (prefix)
                 `(let* ((prefix ,prefix) (then (then-arm)) (else (else-arm)))
                    (%code-concat prefix then
                                  (list (list :br end-label) (list :label else-label))
                                  else
                                  (list (list :label end-label))))))
    ;; Check for fused comparison+branch optimization
    (cond
      ;; Fused comparison: skip IsTruthy (still reset MV)
      ((setq fused-method (compile-if-fused-comparison-p cond-expr))
       (arms `(,@(let ((*in-tail-position* nil))
             (ecase (first fused-method)
               (:binary (compile-binary-call (third fused-method) (second fused-method)))
               (:unary (compile-unary-call (third fused-method) (second fused-method)))
               (:fixnum-cmp (compile-fixnum-cmp (third fused-method) (second fused-method)))
               (:u64-cmp (compile-u64-cmp (third fused-method) (second fused-method)))
               (:u64w-cmp (compile-u64-word-cmp (third fused-method) (second fused-method)))
               (:char-cmp (compile-char-cmp (third fused-method) (second fused-method)))
               (:sym-eq (compile-sym-eq (third fused-method)))
               (:char-lit (compile-char-lit-test (third fused-method) (second fused-method)))
               (:ternary (compile-ternary-call (third fused-method) (second fused-method)))
               (:double-cmp (compile-double-cmp (third fused-method) (second fused-method)))
               (:fixnum-range (compile-fixnum-range-test (first (third fused-method)) (second fused-method)))
               (:sum-cmp (compile-sum-cmp (second fused-method)))
               (:struct-typep (compile-struct-typep
                               (first (third fused-method)) (second fused-method)))))
         (:brfalse ,else-label))))
      ;; (if (and ...) then else): chain brfalse to else for each condition
      ((and (consp cond-expr) (eq (car cond-expr) 'and) (cdr cond-expr))
       (arms `(,@(loop for sub in (cdr cond-expr)
                 append (compile-boolean-branch sub else-label nil)))))
      ;; (if (or ...) then else): chain brtrue to then for each, fall through to else
      ((and (consp cond-expr) (eq (car cond-expr) 'or) (cdr cond-expr))
       (let ((or-true (gen-label "ORTRUE")))
         (arms `(,@(loop for (sub . rest) on (cdr cond-expr)
                   if rest
                     append (compile-boolean-branch sub or-true t)
                   else
                     append (compile-boolean-branch sub else-label nil))
           (:label ,or-true)))))
      ;; (setq v TEST) of a T-or-NIL test: COMPILE-BOOLEAN-BRANCH branches on TEST (LOOP THEREIS).
      ((%setq-boolean-test-p cond-expr)
       (arms `(,@(compile-boolean-branch cond-expr else-label nil))))
      ;; A binding form or a transparent BLOCK as the test. COMPILE-BOOLEAN-BRANCH
      ;; knows how to push the test inward; without this clause the test's value
      ;; is built and handed to IsTruthy, which is what an inlined predicate
      ;; (a LET around a BLOCK) made of every comparison.
      ((and (consp cond-expr)
            (or (and (member (car cond-expr) '(let let*))
                     (%boolean-branchable-let-p (cadr cond-expr) (cddr cond-expr)))
                (%locally-wrapper-p cond-expr)
                (and (eq (car cond-expr) 'block) (cddr cond-expr)
                     (not (%block-returns-to-p (cadr cond-expr) (cddr cond-expr))))
                ;; ...or a call the INLINE proclamation turns into one of those.
                (and (symbolp (car cond-expr))
                     (or (maybe-expand-inline (car cond-expr) cond-expr)
                         (%same-file-inline-expansion (car cond-expr) cond-expr)))
                (%boolean-branch-macro-p cond-expr)
                (%boolean-branchable-control-p cond-expr)))
       (arms `(,@(compile-boolean-branch cond-expr else-label nil))))
      ;; Fused (not x) / (null x): negate the branch
      ((and (consp cond-expr)
            (symbolp (car cond-expr))
            (member (car cond-expr) '(not null))
            (= (length (cdr cond-expr)) 1))
       (let ((inner-fused (compile-if-fused-comparison-p (cadr cond-expr))))
         (cond
          ((and (not inner-fused) (%boolean-branch-macro-p (cadr cond-expr)))
           (arms `(,@(compile-boolean-branch (cadr cond-expr) else-label t))))
          (inner-fused
             ;; Inner expression is fusable: use fused comparison with negated branch
             (arms `(,@(let ((*in-tail-position* nil))
                   (ecase (first inner-fused)
                     (:binary (compile-binary-call (third inner-fused) (second inner-fused)))
                     (:unary (compile-unary-call (third inner-fused) (second inner-fused)))
                     (:fixnum-cmp (compile-fixnum-cmp (third inner-fused) (second inner-fused)))
                     (:u64-cmp (compile-u64-cmp (third inner-fused) (second inner-fused)))
               (:u64w-cmp (compile-u64-word-cmp (third inner-fused) (second inner-fused)))
                     (:char-cmp (compile-char-cmp (third inner-fused) (second inner-fused)))
                     (:sym-eq (compile-sym-eq (third inner-fused)))
               (:char-lit (compile-char-lit-test (third inner-fused) (second inner-fused)))
               (:ternary (compile-ternary-call (third inner-fused) (second inner-fused)))
                     (:double-cmp (compile-double-cmp (third inner-fused) (second inner-fused)))
                     (:fixnum-range (compile-fixnum-range-test (first (third inner-fused)) (second inner-fused)))
               (:sum-cmp (compile-sum-cmp (second inner-fused)))
                     (:struct-typep (compile-struct-typep
                                     (first (third inner-fused)) (second inner-fused)))))
               (:brtrue ,else-label))))  ;; Negate: branch to else when TRUE
          ;; Default: the test of X as a branch (the rewrites of a test position, nested AND / OR / LET, a 3-operand
          ;; comparison), taken when X is true. It was X as a value, a T or NIL object, then IsTruthy.
          (t
             (arms `(,@(compile-boolean-branch (cadr cond-expr) else-label t)))))))  ;; (not x) is false when X is true
      ;; Default: general condition
      (t
       (multiple-value-bind (test neutral) (%truth-test-instrs cond-expr)
         (if (%invoke-test-p test)
             (let ((then (then-arm)) (else (else-arm)))
               (flet ((reset-unless-loops (arm)
                        (if (%loop-back-arm-p arm)
                            arm
                            (%code-concat (list '(:call "MultipleValues.Reset")) arm))))
                 (%code-concat `(,@test (:brfalse ,else-label))
                               (reset-unless-loops then)
                               (list `(:br ,end-label) `(:label ,else-label))
                               (reset-unless-loops else)
                               (list `(:label ,end-label)))))
             (arms `(,@test
               ,@(unless (or neutral (and (consp cond-expr) (eq (car cond-expr) '%hash-walk-next)))
                   '((:call "MultipleValues.Reset")))
               (:brfalse ,else-label)))))))))))

(defun %invoke-test-p (test)
  "True when TEST, an IF test's instructions, ends in a LispFunction call and
   its truth test. Such a call leaves the values channel as the argument calls
   of a self tail call leave it before jumping back to the loop head."
  (let ((tail (last test 3)))
    (when (member (car (last tail)) '((:call "Runtime.IsTruthy") (:call "Runtime.IsNotNil"))
                  :test #'equal)
      (let ((call (if (equal (second tail) '(:call "Runtime.UnwrapMv"))
                      (first tail)
                      (second tail))))
        (and (consp call)
             (or (member (car call) '(:call-same-file :gf-ic1))
                 (and (eq (car call) :callvirt)
                      (or (find (second call) +invoke-names+ :test #'equal)
                          (find (second call) +invoke-mode-names+ :test #'equal)))))))))

(defun %loop-back-arm-p (arm)
  "True when ARM, an IF arm's instructions, ends in the jump back to the head of
   a self tail call loop: its value never leaves the IF."
  (let ((last (code-last-instr arm)))
    (and (consp last) (eq (car last) :br)
         (symbolp (second last))
         (let ((name (symbol-name (second last))))
           (some (lambda (p) (and (> (length name) (length p))
                                  (string= p name :end2 (length p))))
                 '("TCOLOOP" "TCOCHK" "LABELSLOOP"))))))

;;; ============================================================
;;; progn
;;; ============================================================

;;; --- Oversized-progn chunking ---
;;;
;;; The CLR imposes a per-method IL size limit (a few MB for a DynamicMethod). A
;;; progn/implicit-progn body with very many forms: e.g. a data-driven test
;;; suite that bundles 1000+ assertions into one (progn (is ...) ...); emits one
;;; oversized method that JITs to InvalidProgramException. Split such a body into
;;; groups, each wrapped in an immediately-called closure ((lambda () group...)),
;;; so every group compiles to its own method. Closures reuse the existing
;;; capture / boxing / non-local-exit machinery, so semantics are preserved.
;;;
;;; Only the leading forms are grouped; the last form stays inline so its tail
;;; position (self-TCO, multiple-value return) is unchanged.
;;;
;;; Refuse to split when a wrapped form could observe a semantic or codegen change:
;;;  - an enclosing lexical variable captured *by value* (non-boxed) and mutated
;;;    inside the progn: the closure would capture a stale copy; and
;;;  - any enclosing native raw-slot local (Int64 / native float / numeric array);
;;;    a closure capture loads a raw value where an object is required (invalid
;;;    IL). Refusing here is cheap: a progn large enough to need splitting is never
;;;    a hot native numeric loop.

(defvar *progn-chunk-threshold* 256
  "Split a progn body into closures when it has more than this many forms.")
(defvar *progn-chunk-size* 64
  "Leading forms per closure chunk when splitting an oversized progn body.")

(defun %list-longer-than-p (list n)
  "T if LIST has more than N proper elements. Tolerant of an improper (dotted)
   tail; compile-progn is occasionally handed one (e.g. tagbody segments), and
   LENGTH would signal on it where the LAST/BUTLAST path below does not."
  (do ((tail list (cdr tail))
       (i 0 (1+ i)))
      ((not (consp tail)) nil)
    (when (> i n) (return t))))

(defun %group-forms (forms n)
  "Partition FORMS into consecutive groups of at most N."
  (loop for tail = forms then (nthcdr n tail)
        while tail
        collect (loop repeat n for x in tail collect x)))

(defun %wrap-chunk (group)
  "Wrap GROUP (a list of forms) as an immediately-applied nullary lambda
   ((lambda () form...)); compiled to its own method, so the group's CIL lands
   outside the enclosing method's IL budget."
  (list (list* 'lambda nil group)))

(defun %chunk-progn-forms (forms)
  "Rewrite oversized FORMS into leading closure chunks plus the inline last form."
  (let ((head (butlast forms))
        (last-form (car (last forms))))
    (append (mapcar #'%wrap-chunk (%group-forms head *progn-chunk-size*))
            (list last-form))))

(defun %progn-chunk-safe-p (forms)
  "T if the enclosing scope permits wrapping FORMS in closures without changing
   semantics or emitting invalid IL; see the section comment."
  (and (null (cstate-long-locals))
       (null (cstate-native-double-locals))
       (null (cstate-native-single-locals))
       (null (cstate-native-decimal-locals))
       (null (cstate-native-char-locals))
       (null (cstate-u64-locals))
       (null (cstate-simd-locals))
       (null (cstate-numeric-array-locals))
       (let ((value-captured
               (loop for pair in (cstate-locals)
                     for sym = (car pair)
                     unless (boxed-var-p sym) collect (var-name sym))))
         (or (null value-captured)
             (null (intersection
                    (nth-value 0 (find-mutated-and-captured-vars forms value-captured))
                    value-captured :test #'string=))))))

;;; A LET body gets its chunking decision earlier than a bare progn does, and
;;; that timing is the whole point. By the time COMPILE-PROGN runs on a LET body,
;;; the LET has already decided which of its own variables are boxed; so a body
;;; that assigns to one of them is stuck: the variable is a plain slot, a closure
;;; would capture a stale copy, and %PROGN-CHUNK-SAFE-P correctly refuses. That
;;; refusal is what left coalton's (let ((env ..)) (setf ..) x1575) as a single
;;; 17 MB method.
;;;
;;; Rewriting the body into closure chunks BEFORE %COMPILE-LET runs its
;;; capture/mutation scan removes the obstacle instead of overriding it: the scan
;;; then sees the lambdas, finds the variable both captured and mutated, and
;;; boxes it through the existing machinery. No new sharing rules: the chunks
;;; get the same boxed cell any other closure would.
;;;
;;; The enclosing scope still has to pass %PROGN-CHUNK-SAFE-P: variables bound
;;; further out already have their boxing fixed, so a chunk that mutates one of
;;; those would still capture a stale copy. At this point CSTATE-LOCALS holds
;;; exactly those outer variables, this LET's own are not registered yet, so
;;; the existing predicate asks precisely the right question here.

(defun %let-own-native-locals-p (body)
  "T if BODY's declarations give this LET a raw native slot (Int64, native
   float, decimal, numeric array). Those are invisible to CSTATE-LOCALS at
   %COMPILE-LET time because the LET has not established them yet, and a closure
   capturing a raw slot loads a value where an object is required (invalid IL)."
  (or (extract-fixnum-locals body)
      (extract-small-int-locals body)
      (extract-double-float-locals body)
      (extract-single-float-locals body)
      (extract-decimal-locals body)
      (extract-simd-locals body)
      (extract-numeric-array-locals body)))

(defun %maybe-chunk-let-body (real-body body)
  "Rewrite an oversized LET body into leading closure chunks, ahead of the
   capture/mutation analysis. REAL-BODY is BODY minus its declarations."
  (if (and (not *at-toplevel*)
           (%list-longer-than-p real-body *progn-chunk-threshold*)
           (%progn-chunk-safe-p real-body)
           (not (%let-own-native-locals-p body)))
      (%chunk-progn-forms real-body)
      real-body))

;;; A TOPLEVEL progn cannot be chunked into closures (see COMPILE-PROGN), but
;;; under EVAL it does not have to be one method either: its forms share no
;;; lexical variables, so they can run as consecutive methods. A macro that
;;; expands, at top level, into thousands of forms (April's test suite is
;;; (progn (plan 1140) (with-april-context ... <2672 forms>) ...), and
;;; WITH-APRIL-CONTEXT expands to a PROGN) is cut into groups separated by
;;; (:TOPLEVEL-BOUNDARY). COMPILE-TOPLEVEL-EVAL closes each group into a method
;;; of its own. The groups are compiled before any of them runs, exactly as the
;;; one method was, and each form stays a top-level form.

(defun %compile-segmented-toplevel-progn (forms)
  (let ((groups (%group-forms forms *progn-chunk-size*)))
    (append
     (loop for group in (butlast groups)
           append `(,@(let ((*in-tail-position* nil)
                            (*in-mv-context* nil))
                        (compile-progn group))
                    (:pop)
                    (:call "MultipleValues.Reset")
                    (:toplevel-boundary)))
     (compile-progn (car (last groups))))))

(defun %close-toplevel-segments (instrs)
  "Split INSTRS at (:TOPLEVEL-BOUNDARY) and end each piece as a method body:
   the leading pieces return NIL (their value is discarded), the last one returns
   its own value. Without a boundary this is (,@INSTRS (:RET))."
  (let ((segments '()) (current '()))
    (dolist (instr instrs)
      (if (and (consp instr) (eq (car instr) :toplevel-boundary))
          (progn (push (nreverse current) segments) (setf current '()))
          (push instr current)))
    (push (nreverse current) segments)
    (loop for (segment . more) on (nreverse segments)
          append `(,@(peephole-optimize segment)
                   ,@(when more (emit-nil))
                   (:ret)
                   ,@(when more '((:toplevel-boundary)))))))

(defun %compile-discarded-body (forms)
  "FORMS, a body whose value is discarded: every form for effect. The
   multiple-values channel is reset where COMPILE-PROGN would reset it (before
   the last form, after a statement that can touch it); the last form leaves
   the channel as it would have as the body's value."
  (when forms
    (let ((*in-tail-position* nil)
          (*in-mv-context* nil))
      `(,@(%join-statements
           (loop for form in (butlast forms)
                 collect (cons (compile-and-pop form)
                               (if (and (consp form) (member (car form) '(%check-simple-decl %check-arg-decl %tco-checks-done)))
                                   t
                                   :default))))
        ,@(compile-and-pop (car (last forms)))))))

(defun %compile-discarded-block (form)
  "(BLOCK name . body) for effect (see COMPILE-AND-POP): the body as statements
   with no result slot, when no RETURN-FROM naming the block is visible and the
   body is short enough not to be chunked. A RETURN-FROM a macro produces aborts
   to the ordinary BLOCK, as in a test position (*TRANSPARENT-BLOCKS*)."
  (let ((name (cadr form)) (body (cddr form)))
    (if (or (%list-longer-than-p body *progn-chunk-threshold*)
            (%block-opaque-p form)
            (%block-returns-to-p name body))
        `(,@(compile-expr form) (:pop))
        (let* ((tag (list '#:transparent-block))
               (result (let ((*lexical-decl-frames* (%push-decl-frame :block (list name) nil))
                            (*transparent-blocks*
                               (cons (list* name tag (%block-identity name))
                                     *transparent-blocks*))
                             (*inlining-stack* (inline-guard-stack name)))
                         (catch tag
                           (%compile-discarded-body body)))))
          (if (eq result :transparent-block-aborted)
              (progn (%note-block-opaque form)
                     `(,@(compile-expr form) (:pop)))
              result)))))

(defun compile-progn (forms)
  (cond
    ((null forms) (emit-nil))
    ;; Single form: inherits *in-tail-position* from caller
    ((null (cdr forms)) (compile-expr (car forms)))
    ;; Oversized toplevel body under EVAL: consecutive methods (above).
    ((and *at-toplevel*
          *toplevel-segments-p*
          (%list-longer-than-p forms *progn-chunk-threshold*))
     (%compile-segmented-toplevel-progn forms))
    ;; Oversized non-toplevel body: split into closure chunks (below). A TOPLEVEL
    ;; progn must NOT be chunked: its forms are definitions (defun/defvar/
    ;; defmacro/eval-when) whose top-level processing (compile-time side effects,
    ;; :toplevel-boundary, macro registration) would be lost inside a lambda. The
    ;; whole dotcl core is cross-compiled as one giant toplevel progn, so chunking
    ;; it corrupts everything (e.g. the loop keyword universe). Toplevel progns
    ;; already have their own :toplevel-boundary splitting.
    ((and (not *at-toplevel*)
          (%list-longer-than-p forms *progn-chunk-threshold*)
          (%progn-chunk-safe-p forms))
     (compile-progn (%chunk-progn-forms forms)))
    (t (%code-concat
        ;; Non-last forms: never in tail position, and their values are
        ;; discarded so an MV-propagating context (e.g. block value position)
        ;; must not leak into them: subforms would skip UnwrapMv and leak
        ;; raw MvReturn objects into single-value positions.
        (let ((*in-tail-position* nil)
              (*in-mv-context* nil)
              ;; Whether an earlier form's compile-time side effect has to reach the
              ;; compilation of the later ones. Read before COMPILE-AND-POP rebinds
              ;; *AT-TOPLEVEL* for the subform.
              (ct-order-p (and *at-toplevel* (not *cross-compiling*))))
          (%join-statements
           (loop for form in (butlast forms)
                collect (let ((instrs
                               (cons (compile-and-pop form)
                                     ;; Produces no values to reset, and when it is
                                     ;; elided it must leave nothing behind at all.
                                     (if (and (consp form) (member (car form) '(%check-simple-decl %check-arg-decl %tco-checks-done)))
                                         t
                                         :default))))
                         ;; After this form is compiled, before the next one is:
                         ;; the next form's macroexpansion has to see the effect.
                         ;; Cross-compilation is excluded: the core is compiled as
                         ;; one giant toplevel progn under a driver that manages the
                         ;; host package itself, and perturbing that is a separate
                         ;; question from CLHS conformance for user code.
                         (when (and ct-order-p (%toplevel-ct-eval-form-p form))
                           (try-eval form))
                         instrs))))
        ;; Last form: inherits outer *in-tail-position*
        (compile-expr (car (last forms)))))))

(defun %fused-value-form (expr)
  "The code of EXPR, a comparison the test position compiles to one fused compare, as a value: T or NIL.
   NIL when the test position has no such compare for it (the caller makes the call), so this cannot loop."
  (and (consp expr) (symbolp (car expr))
       (compile-if-fused-comparison-p expr)
       (compile-expr (list 'if expr t nil))))
