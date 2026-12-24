;;; cil-forms-flet.lisp: macrolet, symbol-macrolet, flet / labels
;;; Part of the CIL compiler (A2 instruction list architecture)

(in-package :dotcl.cil-compiler)

(defun %macrolet-lexical-operators (macro-defs expanders)
  "*LEXICAL-OPERATORS* extended with the MACROLET bindings of MACRO-DEFS, whose
   expanders are EXPANDERS, one per definition (NIL: the definition is skipped).
   Of two definitions of one name the later wins."
  (let ((new '()))
    (loop for def in macro-defs
          for fn in expanders
          when (and fn (consp def) (symbolp (car def)))
            do (push (cons (car def) fn) new))
    (nconc new *lexical-operators*)))

(defun %flet-lexical-operators (names)
  "*LEXICAL-OPERATORS* extended with the FLET / LABELS names NAMES that hide a
   macro (the list %FLET-MACRO-SHADOWS returns)."
  (append (mapcar #'list names) *lexical-operators*))

(defun %compile-scope-mini-env ()
  "The %MINI-EVAL environment a MACROLET expander is made in: the enclosing
   MACROLET and SYMBOL-MACROLET bindings of the code being compiled.
   CLHS MACROLET: the expander is defined in the lexical environment of the
   MACROLET form, so those local macros are visible in its body. The compiler
   keeps them in *MACROS* / *SYMBOL-MACROS* only while it compiles the body, so
   an expander that expanded them when it ran already worked; but a closure the
   expander makes and returns (it ends up in the expansion as a literal) runs
   later, after they are gone, and saw a local macro call as a call to an
   undefined function. Put in the environment, the closure keeps them."
  (let ((env '()) (seen '()))
    (dolist (sb *symbol-macros*)
      (let ((name (car sb)))
        (unless (or (member name seen :test #'eq) (lookup-local name))
          (push name seen)
          (push (cons name (list *%mini-symbol-macro-marker* (cdr sb))) env))))
    (let ((macros '()) (seen-ops '()))
      (dolist (op *lexical-operators*)
        (let ((name (car op)))
          (unless (member name seen-ops :test #'eq)
            (push name seen-ops)
            ;; (NAME) is an FLET binding hiding a macro: nothing to expand.
            (when (cdr op)
              (push (cons name (cdr op)) macros)))))
      (when macros
        (push (cons '%mini-macros (nreverse macros)) env)))
    (nreverse env)))

(defun compile-macrolet (macro-defs body &optional (compile-body #'compile-progn))
  "Compile (macrolet ((name (params) body...) ...) body...): the local macros are
   bound in *LEXICAL-OPERATORS* while the body is compiled (by COMPILE-BODY,
   given the forms after the declarations)."
  (let ((expanders
          (mapcar (lambda (def)
                    ;; The surrounding flet, so the expander can call
                    ;; enclosing local functions at expansion time.
                    (%macrolet-expander (cadr def) (cddr def) *compile-time-flet-defs* (car def)))
                  macro-defs)))
    ;; Handle (declare (special ...)) in body: remove those vars from *locals*
    ;; so they use dynamic binding (like locally does)
    (multiple-value-bind (declared-specials real-body) (extract-specials body)
      (let* ((*cstate* (if declared-specials
                           (cstate-with *cstate* +cs-locals+
                                        (remove-locals-shadowed-by declared-specials
                                                                   (cstate-locals)))
                           *cstate*))
             ;; Push this macrolet onto *macroexpand-scope* so a form shared (by a
             ;; splicing macro) between this shadowing scope and an outer scope is
             ;; cached separately per scope. MACRO-DEFS is the source
             ;; cons the analysis walk pushes too, keeping the two passes in sync.
             ;; *macrolet-shadowed* carries the same names to COMPILE-FORM's
             ;; dispatcher, which would otherwise reach the built-in handler for a
             ;; name like WHEN before ever looking for this binding.
             (*macroexpand-scope* (cons macro-defs *macroexpand-scope*))
             (*lexical-decl-frames* (%push-decl-frame :macrolet macro-defs body))
             (*macrolet-source-defs* (cons macro-defs *macrolet-source-defs*))
             (*macrolet-shadowed* (append (mapcar #'car macro-defs)
                                          *macrolet-shadowed*))
             (*lexical-operators* (%macrolet-lexical-operators macro-defs expanders)))
        (funcall compile-body real-body)))))

(defun compile-symbol-macrolet (bindings body &optional (compile-body #'compile-progn))
  "Compile (symbol-macrolet ((sym expansion)...) body...).
   Temporarily extends *symbol-macros* with new bindings. COMPILE-BODY compiles
   the body forms without the declarations."
  ;; Validate (constant / globally special name, or a body (declare (special n))
  ;; naming one of them). The predicate is shared with the %MINI-EVAL case so the
  ;; two evaluators cannot drift apart on what is a program error.
  (when (symbol-macrolet-violation-p bindings body)
    (return-from compile-symbol-macrolet
      (compile-expr `(error 'program-error))))
  (let* ((*symbol-macros* (append (mapcar (lambda (b) (cons (car b) (cadr b)))
                                          bindings)
                                  *symbol-macros*))
         ;; A symbol-macro shadows an enclosing lexical variable of the same name
         ;; inside the body (CLHS 5.1.2.1: inner binding wins). Drop such locals so
         ;; compile-var-ref falls through lookup-local to the symbol-macro instead of
         ;; resolving the outer variable. Without this, e.g. (with-accessors ((x acc))
         ;; x x), where the accessor var name equals the instance-form variable,
         ;; read the instance itself, not (acc instance).
         (*cstate* (cstate-with *cstate* +cs-locals+
                                (remove-locals-shadowed-by (mapcar #'car bindings)
                                                           (cstate-locals))))
         ;; Push this symbol-macrolet onto *macroexpand-scope* (like compile-macrolet)
         ;; so a macro call form shared by a splicing macro between this scope and an
         ;; outer/sibling scope is cached separately per scope. Without this, a
         ;; recursive macro that nests symbol-macrolet and splices its body into both
         ;; if-arms (serapeum %with-boolean) reuses the outer-scope expansion for the
         ;; inner-scope form: the inner symbol-macro binding is lost. BINDINGS
         ;; is the source cons the analysis walk pushes too, keeping the passes in sync.
         (*macroexpand-scope* (cons bindings *macroexpand-scope*))
         (*lexical-decl-frames* (%push-decl-frame :symbol-macrolet bindings body)))
    ;; Process free special declarations (like locally does)
    (multiple-value-bind (declared-specials real-body) (extract-specials body)
      (if (null declared-specials)
          (funcall compile-body real-body)
          (let* ((*specials* (append declared-specials *specials*))
                 (*cstate* (cstate-with *cstate* +cs-locals+
                                        (remove-locals-shadowed-by declared-specials
                                                                   (cstate-locals)))))
            (funcall compile-body real-body))))))

;;; --- FLET/LABELS capture lifting ---
;;;
;;; A local function that closes over anything builds a LispFunction every time
;;; control enters its FLET, and a LispFunction is 248 bytes. A local function
;;; that closes over NOTHING is compiled once as a constant and costs nothing. So
;;; when the captured variables can be passed as extra arguments instead, the
;;; local function drops into the constant path and the per-entry allocation goes
;;; to zero. The captured variable keeps its own name as the extra parameter, so
;;; the body needs no rewriting -- references to it resolve to the parameter.
;;;
;;; This is only valid while every call site can still reach the same BINDING the
;;; body would have closed over. That is checked at each call site by slot
;;; identity, not by name: if the variable no longer resolves to the slot it had
;;; where the FLET was written -- an inner binding shadows it, or the call sits
;;; inside a nested closure that captured a copy -- the whole lifted compile is
;;; thrown away and the form is recompiled the ordinary way.

(defun %lift-capture-tag (entry)
  "The abort tag of a lifted local-function ENTRY, or NIL. Each lifted FLET has
   its own tag: a call site must unwind to the FLET whose entry it consulted, not
   to whichever lifted FLET happens to be innermost."
  (fifth entry))

(defun %liftable-block-tag-p (name)
  "T when NAME is the synthetic variable of a NAMED block that is in scope here,
   so passing it as an argument gives the lifted function a working RETURN-FROM.

   BLOCK NIL is excluded. Every LOOP, DO and DOLIST establishes one, so several
   are in scope at once and the innermost is not the one the local function was
   written against -- the slot-identity check at the call site then aborts the
   lift from inside a block whose own compilation is already under way."
  (and (cstate-block-tags)
       (find-if (lambda (b)
                  (and (car b) (string= (block-tag-var-name (car b)) name)))
                (cstate-block-tags))
       t))

(defun %lifted-sibling-entry (cell-sym)
  "The *LOCAL-FUNCTIONS* entry of the capture-lifted local function whose function cell is the variable CELL-SYM, when
   a lifted function can call it from its own body, else NIL.    inline-planned, and a cell that still resolves to the slot the entry holds."
  (let ((n (var-name cell-sym)))
    (when (and *lift-siblings* (> (length n) 10) (string= n "__LABELFN_" :end1 10))
      (let ((e (find (subseq n 10) (cstate-local-functions) :key (function first) :test (function equal))))
        (and e (fourth e) (not (third e)) (null (eighth e))
             (eq (lookup-local cell-sym) (second e))
             e)))))

(defun %lift-captures (params body)
  "The lexical locals BODY closes over that can be passed as extra required
   parameters instead, as a list of (SYMBOL . SLOT-KEY), or :NONE when some
   capture cannot be.

   A capture is liftable only when reading it at a call site is the same as
   reading it in the closure would have been. Boxed variables are excluded
   because boxing means the variable is assigned somewhere, so its value at call
   time and at FLET-entry time can differ. Natively-typed slots (Int64, r8, r4,
   Decimal) are excluded because passing one as an argument would box it, moving
   the allocation rather than removing it. Synthetic slots (block tags, tagbody
   ids, labels cells) are excluded because they are machinery the closure
   protocol re-establishes from the env, not values the body reads."
  (let ((caps '()))
    (dolist (sym (find-free-vars-with-defaults params body) (nreverse caps))
      (let ((entry (local-entry sym)))
        (when entry
          (let ((sib (%lifted-sibling-entry sym)))
            (when sib
              ;; The sibling is called from the body: its function object goes in as a parameter and the
              ;; variables it needs follow it, each still the very slot the sibling was lifted against.
              (dolist (c (fourth sib))
                (unless (eq (lookup-local (car c)) (cdr c))
                  (return-from %lift-captures :none)))
              (pushnew (cons (car entry) (cdr entry)) caps :key #'cdr)
              (dolist (c (fourth sib))
                (pushnew (cons (car c) (cdr c)) caps :key #'cdr))))
          (when (and (not (%lifted-sibling-entry sym))
                     (or (boxed-var-p sym)
                    ;; A synthetic slot -- a block tag, a tagbody id, a labels
                    ;; cell -- is not a value the body reads. COMPILE-LAMBDA
                    ;; rebuilds the block/go tables from the captured ENV, and a
                    ;; lifted function has no env, so a RETURN-FROM out of one
                    ;; would find no block at all.
                    (and (%synthetic-capture-name-p (var-name (car entry)))
                         (not (%liftable-block-tag-p (var-name (car entry)))))
                    (native-slot-p sym (cstate-long-locals))
                    (native-slot-p sym (cstate-native-double-locals))
                    (native-slot-p sym (cstate-native-single-locals))
                    (native-slot-p sym (cstate-native-decimal-locals))
                    (native-slot-p sym (cstate-native-char-locals))
                    (native-slot-p sym (cstate-u64-locals))
                    (simd-native-local sym)))
            (return-from %lift-captures :none))
          (pushnew (cons (car entry) (cdr entry)) caps :key #'cdr))))))

(defun %symbol-only-in-operator-position-p (name forms)
  "T when the symbol NAME occurs in FORMS only as the operator of a call.
   Anything else -- #'NAME, NAME as an argument, NAME inside a quoted form's
   neighbours -- means the function is used as a VALUE, which a lifted function
   cannot be: its arity no longer matches what it was written with."
  (labels ((walk (x)
             (cond ((eq x name) nil)
                   ((not (consp x)) t)
                   ((eq (car x) 'quote) t)
                   ;; A declaration names the function without using its value:
                   ;; (declare (inline f)) is a hint about calls to F, and
                   ;; treating it as a value reference would decline every local
                   ;; function anyone bothered to declare.
                   ((eq (car x) 'declare) t)
                   (t (let ((rest (if (eq (car x) name) (cdr x) x)))
                        (loop
                          (cond ((null rest) (return t))
                                ((not (consp rest)) (return (walk rest)))
                                ((not (walk (car rest))) (return nil))
                                (t (setq rest (cdr rest)))))))))) 
    (every #'walk forms)))

(defun %labels-self-free-p (name forms)
  "T when FORMS -- one LABELS definition.s own body -- never names itself.
   Such a definition is an FLET: nothing can see the binding the box exists for.

   (RETURN-FROM NAME ...) does not count. It names the implicit BLOCK, not the
   function, and FLET establishes that block too. Excluding it would decline
   every local function that returns early, which is most of them."
  (labels ((walk (x)
             (cond ((eq x name) nil)
                   ((not (consp x)) t)
                   ;; A quoted constant is data: a symbol inside it names
                   ;; nothing, so descending is both pointless and unsafe. A
                   ;; literal read with #n= can be circular, and this walk has
                   ;; no cycle detection -- it ran off the stack instead.
                   ;; %SYMBOL-ONLY-IN-OPERATOR-POSITION-P, the FLET-side walker,
                   ;; already stops here, which is why FLET never showed it.
                   ((eq (car x) 'quote) t)
                   ((and (eq (car x) 'return-from) (eq (cadr x) name))
                    (walk (cddr x)))
                   (t (and (walk (car x)) (walk (cdr x)))))))
    (every #'walk forms)))

(defun %lift-plan (fdef body)
  "The lift plan for one FLET definition FDEF as (PARAMS CAPS), or NIL.
   BODY is the FLET body, which decides whether the function is ever used as a
   value. Only symbol-named, required-only functions qualify, and the lifted
   arity has to stay inside the direct-call range."
  (let ((name (car fdef))
        (params (cadr fdef))
        (fn-body (cddr fdef)))
    (and (symbolp name)
         (labels-required-only-params-p params)
         (%symbol-only-in-operator-position-p name body)
         (let ((caps (%lift-captures params fn-body)))
           (and (consp caps)
                ;; 8 is where the direct-call entries stop. It used to have to be
                ;; 6: INVOKE7 and INVOKE8 built the debugger's frame array on
                ;; every call, which turned lifting into a per-ENTRY saving paid
                ;; for by a per-CALL cost, and a local function is normally called
                ;; more than once per entry. Those two entries now skip the array
                ;; for an anonymous callee, exactly as INVOKE5/INVOKE6 do, so the
                ;; cost is gone and the trade needs no counting again. Arity 7,
                ;; eight calls per entry: 2528 B unlifted, 2848 lifted before that
                ;; fix, 2208 after.
                (<= (+ (length params) (length caps)) 8)
                (notany (lambda (c) (member (car c) params :test #'eq)) caps)
                (list params caps))))))

(defun %lift-capture-declarations (caps fn-body)
  "FN-BODY with a DECLARE of the type of each captured variable that the enclosing scope knows to be
   a fixnum or a double-float: a lifted function takes its captures as extra parameters, which would
   otherwise be untyped boxed values (a loop variable started from one allocated a Fixnum a step)."
  (let ((fix '()) (dbl '()) (arrs '()))
    (dolist (c caps)
      (let ((v (car c)))
        (when (and (symbolp v) v)
          (cond ((fixnum-exact-p v) (push v fix))
                ((double-float-typed-p v) (push v dbl))
                ;; An array whose (SIMPLE-ARRAY ELT DIMS) type the enclosing scope knows is passed as a
                ;; parameter of that type, so the lifted body reads it on the unboxed element path as the
                ;; enclosing function does (a SIFT local function of a heapsort, called from loops).
                ((array-spec-local v) (push (cons (array-spec-local v) v) arrs))))))
    (if (or fix dbl arrs)
        (cons `(declare ,@(when fix `((type fixnum ,@(nreverse fix))))
                        ,@(when dbl `((type double-float ,@(nreverse dbl))))
                        ,@(loop for (spec . v) in (nreverse arrs) collect `(type ,spec ,v)))
              fn-body)
        fn-body)))

(defun %calls-inside-lambda-p (name forms)
  "True when a call to NAME (or a mention of it) occurs inside a LAMBDA form of FORMS."
  (labels ((mentions (x)
             (cond ((eq x name) t)
                   ((atom x) nil)
                   ((eq (car x) 'quote) nil)
                   (t (or (mentions (car x)) (mentions (cdr x))))))
           (walk (x)
             (cond ((atom x) nil)
                   ((eq (car x) 'quote) nil)
                   ((and (eq (car x) 'lambda) (mentions (cdr x))) t)
                   (t (or (walk (car x)) (walk (cdr x)))))))
    (some #'walk forms)))

(defun make-local-inline-plan (name params fn-body)
  "The plan MAYBE-EXPAND-LOCAL-INLINE substitutes at a call site, or NIL when
   this local function cannot be substituted at all. Built where the FLET or
   LABELS is compiled, so the snapshot it takes is the definition's own
   environment -- the whole point of the plan.

   Refused for a lambda list that is not all-required (an &optional/&key/&rest
   expansion would have to replicate defaulting rules; the ordinary call already
   does), for a body past *LOCAL-INLINE-BODY-SIZE-LIMIT*, and for a body that
   names itself -- a substituted copy would call the binding it is inside."
  (when (and name
             (symbolp name)
             (every #'symbolp params)
             (%local-inline-lambda-list-ok-p params)
             (%labels-self-free-p name fn-body)
             (< (%form-size fn-body (1+ *local-inline-body-size-limit*))
                (1+ *local-inline-body-size-limit*)))
    (let ((decls '())
          (rest (if (and (stringp (car fn-body)) (cdr fn-body)) (cdr fn-body) fn-body))
          ;; NAME is excluded along with the parameters. A self-free body can
          ;; still name itself in a RETURN-FROM, which names the implicit
          ;; block -- and the expansion rebuilds that block itself, so the
          ;; name means there exactly what it meant here. Left in, it would
          ;; refuse every early-returning local function, which is most of
          ;; them: at the call site the name is bound to the very binding
          ;; being substituted, and where the body was written it was not.
          (snapshot (%local-inline-snapshot fn-body (cons name params))))
      (when (eq snapshot :refuse)
        (return-from make-local-inline-plan nil))
      ;; The leading declarations stay OUTSIDE the block: they belong to the
      ;; binding form's body, and (block name (declare ...)) is not a
      ;; declaration position (same reason as MAYBE-EXPAND-INLINE).
      (loop while (and (consp rest) (consp (car rest)) (eq (caar rest) 'declare))
            do (push (pop rest) decls))
      (let ((rest-pos (position '&rest params)))
        (list name
              ;; The required parameters only; a &REST variable is the last element (below).
              (if rest-pos (subseq params 0 rest-pos) params)
              (nreverse decls) rest
              ;; The implicit block only has to be built where something returns
              ;; from it -- the same test the closure path uses to decide.
              (%forms-may-return-from-p name rest)
              snapshot
              ;; How many call sites took a copy.
              (list 0)
              ;; The &REST variable, bound to a list of the extra arguments, or NIL.
              (and rest-pos (nth (1+ rest-pos) params)))))))

(defun %local-inline-lambda-list-ok-p (params)
  "True for a lambda list of required parameters, optionally followed by &REST and one variable:
   what a substituted copy can bind (the extra arguments become a list)."
  (let ((rest-pos (position '&rest params)))
    (if rest-pos
        (and (= (length params) (+ rest-pos 2))
             (notany (lambda (p) (and (member p lambda-list-keywords) (not (eq p '&rest))))
                     params))
        (notany (lambda (p) (member p lambda-list-keywords)) params))))


(defun %nlx-local-fn-p (name fn-body &optional (depth 0))
  "T when FN-BODY, the body of local function NAME, returns from a named block
   outside itself, or calls a substitutable local function that does. Called as
   its own method, such a RETURN-FROM can only leave by throwing."
  (let ((self (local-fn-block-name name)))
    (labels ((walk (x inner)
               (cond ((atom x) nil)
                     ((eq (car x) 'quote) nil)
                     ((and (eq (car x) 'return-from) (consp (cdr x))
                           (cadr x) (symbolp (cadr x))
                           (not (eq (cadr x) self))
                           (not (member (cadr x) inner :test #'eq))
                           (assoc (cadr x) (cstate-block-tags)))
                      t)
                     ((and (eq (car x) 'block) (consp (cdr x)))
                      (walk-list (cddr x) (cons (cadr x) inner)))
                     ((and (symbolp (car x)) (car x) (< depth 4)
                           (not (eq (car x) name))
                           (let ((plan (nth 5 (local-function-entry (car x)))))
                             (and plan (%nlx-local-fn-p (first plan) (fourth plan)
                                                        (1+ depth))))))
                     (t (walk-list x inner))))
             (walk-list (l inner)
               (do ((r l (cdr r)))
                   ((atom r) nil)
                 (when (walk (car r) inner) (return t)))))
      (walk-list fn-body '()))))

(defvar *nlx-inline-body-size-limit* 200
  "Largest local function body, in conses, substituted only because it returns
   from an outer block.")

(defvar *small-local-inline-body-size* 32
  "Largest local function body, in conses, substituted without an INLINE
   declaration (%SMALL-LOCAL-FN-P).")

(defun %small-local-fn-decl-p (form)
  "True when FORM is a DECLARE whose specifiers only declare types, IGNORE /
   IGNORABLE or OPTIMIZE: the substituted LET checks those types as the out-of-line entry does."
  (and (consp form) (eq (car form) 'declare)
       (every (lambda (spec)
                (and (consp spec) (symbolp (car spec)) (car spec)
                     (not (member (car spec)
                                  '(special inline notinline ftype dynamic-extent
                                    declaration)))))
              (cdr form))))

(defun %small-local-fn-p (fdef)
  "True when FDEF, an FLET definition, is substituted at its calls without being
   declared INLINE: a required-only lambda list and a body of at most
   *SMALL-LOCAL-INLINE-BODY-SIZE* conses that declares nothing but types."
  (let ((params (cadr fdef))
        (fn-body (cddr fdef)))
    (and (listp params)
         (every (lambda (p) (and p (symbolp p) (not (member p lambda-list-keywords))))
                params)
         (consp fn-body)
         (every (lambda (f) (or (not (and (consp f) (eq (car f) 'declare)))
                                (%small-local-fn-decl-p f)))
                fn-body)
         (not (stringp (car fn-body)))
         (<= (%form-size fn-body (1+ *small-local-inline-body-size*))
             *small-local-inline-body-size*))))

(defun %form-may-have-ltv-p (form depth)
  "T when FORM, after its macros are expanded, may contain LOAD-TIME-VALUE (or a
   macro expander signals). A copy per call site would evaluate it once per copy."
  (cond
    ((atom form) nil)
    ((eq (car form) 'quote) nil)
    ((eq (car form) 'load-time-value) t)
    ((member (car form) '(lambda named-lambda))
     (let* ((namedp (eq (car form) 'named-lambda))
            (rest (if namedp (cddr form) (cdr form))))
       (and (consp rest)
            (or (%scan-code-forms (lambda (f) (%form-may-have-ltv-p f depth))
                                  (%lambda-list-init-forms (car rest)))
                (%scan-code-forms (lambda (f) (%form-may-have-ltv-p f depth))
                                  (cdr rest))))))
    ((member (car form) '(flet labels))
     (or (%scan-code-forms
          (lambda (fdef)
            (and (consp fdef)
                 (%form-may-have-ltv-p (cons 'lambda (cdr fdef)) depth)))
          (cadr form))
         (%scan-code-forms (lambda (f) (%form-may-have-ltv-p f depth)) (cddr form))))
    ((member (car form) '(let let*))
     (or (%scan-code-forms (lambda (b) (and (consp b) (%form-may-have-ltv-p (cadr b) depth)))
                           (cadr form))
         (%scan-code-forms (lambda (f) (%form-may-have-ltv-p f depth)) (cddr form))))
    ((and (symbolp (car form)) (%macro-expander-here (car form)))
     (or (>= depth *macro-expand-depth-limit*)
         (if (%macro-expander-takes-environment-p
              (car form) (%macro-expander-here (car form)))
             t
             (handler-case
                 (let ((expanded (%return-from-scan-macroexpand
                                  form (%macro-expander-here (car form)))))
                   (if (equal expanded form)
                       (%scan-code-forms (lambda (f) (%form-may-have-ltv-p f depth)) (cdr form))
                       (%form-may-have-ltv-p expanded (1+ depth))))
               (error () t)))))
    (t (%scan-code-forms (lambda (f) (%form-may-have-ltv-p f depth)) form))))

(defun %notinline-declared-in-p (name tree)
  "Does TREE hold a (NOTINLINE ... NAME ...) declaration anywhere, in a nested
   LOCALLY, LET or lambda included? A NOTINLINE there makes the calls it covers
   go through the function object, so the object has to exist. Quoted data that
   looks like one only costs the substitution, which is the safe side."
  (let ((seen 0))
    (labels ((walk (x)
               (cond ((not (consp x)) nil)
                     ((> (incf seen) 20000) t)
                     ((and (symbolp (car x)) (string= (symbol-name (car x)) "NOTINLINE")
                           (member name (cdr x) :test #'eq))
                      t)
                     ;; Each cell of the list counts: a circular literal in quoted
                     ;; data has no end, and the budget is what stops the walk.
                     (t (loop for rest = x then (cdr rest)
                              while (consp rest)
                              thereis (or (> (incf seen) 20000) (walk (car rest))))))))
      (walk tree))))

(defvar *boxed-capture-inline-body-size* 60
  "Largest local function body, in conses, substituted because it assigns a variable of
   the enclosing function (%BOXED-CAPTURE-FN-P).")

(defun %calls-inlinable-local-fn-p (forms)
  "True when FORMS call, as an operator, a local function in scope that is substituted
   at its calls: what the substituted body reads becomes this function's own."
  (labels ((walk (x)
             (cond ((not (consp x)) nil)
                   ((eq (car x) (quote quote)) nil)
                   (t (or (and (symbolp (car x)) (car x)
                               (let ((e (local-function-entry (car x))))
                                 (and e (sixth e) t)))
                          (do ((r x (cdr r)))
                              ((not (consp r)) nil)
                            (when (walk (car r)) (return t))))))))
    (walk forms)))

(defun %boxed-capture-fn-p (fdef)
  "True when FDEF, an FLET definition, is small enough to substitute and its body
   reads a variable of the enclosing function that is assigned somewhere. Out of
   line that variable lives in a box and every counter step allocates; substituted,
   it stays an ordinary local of the enclosing function."
  (let ((params (cadr fdef))
        (fn-body (cddr fdef)))
    (and (listp params)
         (every (lambda (p) (and p (symbolp p) (not (member p lambda-list-keywords))))
                params)
         (consp fn-body)
         (every (lambda (f) (or (not (and (consp f) (eq (car f) (quote declare))))
                                (%small-local-fn-decl-p f)))
                fn-body)
         (not (stringp (car fn-body)))
         (<= (%form-size fn-body (1+ *boxed-capture-inline-body-size*))
             *boxed-capture-inline-body-size*)
         (or (some (lambda (sym) (and (local-entry sym) (boxed-var-p sym)))
                   (find-free-vars-with-defaults params fn-body))
             (%calls-inlinable-local-fn-p fn-body)))))

(defvar *medium-local-inline-body-size* 200
  "Largest local function body, in conses, substituted without an INLINE declaration when its
   calls are few (%MEDIUM-LOCAL-FN-P).")

(defvar *medium-local-inline-total-size* 400
  "Largest body size times number of call sites substituted without an INLINE declaration
   (%MEDIUM-LOCAL-FN-P): bounds the code the copies add.")

(defun %local-fn-call-count (name forms)
  "How many times NAME is the operator of a call in FORMS, quoted data not looked at."
  (let ((n 0))
    (labels ((walk (x)
               (when (and (consp x) (not (eq (car x) 'quote)))
                 (when (eq (car x) name) (incf n))
                 (do ((r x (cdr r)))
                     ((not (consp r)))
                   (walk (car r))))))
      (walk forms))
    n))

(defun %medium-local-fn-p (fdef body)
  "True when FDEF, an FLET definition, is substituted at its calls although larger than
   %SMALL-LOCAL-FN-P allows: a required-only lambda list, a body that declares nothing but types,
   at most 8 calls in BODY, and a body size times the number of calls within
   *MEDIUM-LOCAL-INLINE-TOTAL-SIZE*. Out of line, the arguments and the result are boxed at every
   call; substituted, they stay raw locals."
  (let ((params (cadr fdef))
        (fn-body (cddr fdef)))
    (and (listp params)
         (every (lambda (p) (and p (symbolp p) (not (member p lambda-list-keywords))))
                params)
         (consp fn-body)
         (every (lambda (f) (or (not (and (consp f) (eq (car f) 'declare)))
                                (%small-local-fn-decl-p f)))
                fn-body)
         (not (and (stringp (car fn-body)) (null (cdr fn-body))))
         (let ((size (%form-size fn-body (1+ *medium-local-inline-body-size*)))
               (calls (%local-fn-call-count (car fdef) body)))
           (and (<= size *medium-local-inline-body-size*)
                (<= 1 calls 8)
                (<= (* size calls) *medium-local-inline-total-size*))))))

(defun %implicit-inline-names (fn-defs body &optional small)
  "The names of FN-DEFS to substitute at their call sites: those BODY declares
   INLINE, and those %NLX-LOCAL-FN-P picks unless BODY declares them NOTINLINE.
   With SMALL, also the %SMALL-LOCAL-FN-P ones."
  (let ((names (extract-inline body))
        (notinline (extract-notinline body)))
    (dolist (d fn-defs names)
      (when (and (symbolp (car d)) (car d)
                 (not (member (car d) names :test #'eq))
                 (not (member (car d) notinline :test #'eq))
                 (not (%notinline-declared-in-p (car d) body))
                 (or (and small (or (%small-local-fn-p d) (%boxed-capture-fn-p d)
                                    (%medium-local-fn-p d body)))
                     (and (< (%form-size (cddr d) *nlx-inline-body-size-limit*)
                             *nlx-inline-body-size-limit*)
                          (%nlx-local-fn-p (car d) (cddr d))))
                 (not (%form-may-have-ltv-p (cons 'progn (cddr d)) 0)))
        (push (car d) names)))))

(defun local-fn-block-name (name)
  "The name of the implicit BLOCK around the body of a local function named
   NAME: NAME itself, or G for (SETF G)."
  (cond ((symbolp name) name)
        ((and (consp name) (eq (car name) 'setf) (symbolp (cadr name))) (cadr name))
        (t nil)))

(defun %local-fn-block-body (name fn-body)
  "FN-BODY of the local function NAME, with its forms inside the implicit block
   when something returns from it. The leading declarations (and a docstring)
   stay outside: they are about the parameters, and a BLOCK takes none."
  (let ((bname (local-fn-block-name name)))
    (if (and bname (%forms-may-return-from-p bname fn-body))
        (let ((doc (and (stringp (car fn-body)) (cdr fn-body) (list (car fn-body)))))
          (multiple-value-bind (decls rest)
              (%split-leading-declares (if doc (cdr fn-body) fn-body))
            `(,@doc ,@decls (block ,bname ,@rest))))
        fn-body)))

;;; --- Local functions that return from an outer block without an exception ---
;;;
;;; A LABELS / FLET function that does (RETURN-FROM B ...) for a block B outside
;;; itself, and is only ever called by name, hands the caller a BLOCK-EXIT-TOKEN
;;; instead of throwing: the function ends as if the RETURN-FROM were a return of
;;; the token, and every call of such a function (entry element 7: (GS . BLOCKS))
;;; looks at the result (see %EXIT-TOKEN-CHECK-INSTRS). GS names the block that
;;; stands for the function's own body, marked by the PFN-EXIT property.

(defun %pfn-fn-facts (params fn-body)
  "(values EXIT-BLOCKS CALLED) for a local function: the names of the blocks
   outside it that its body returns from, and the mangled names of the local
   functions it calls (or names). Read off the free variables, which the
   expansion of macros has been through."
  (let ((exits '()) (calls '()))
    (dolist (sym (find-free-vars-with-defaults params fn-body))
      (let ((n (var-name sym)))
        (when (and (> (length n) 6) (string= n "%BTAG-" :end1 6))
          (dolist (e (cstate-block-tags))
            (when (and (car e) (symbolp (car e))
                       (not (get (car e) 'pfn-exit))
                       (string= (block-tag-var-name (car e)) n))
              (pushnew (car e) exits))))
        (when (and (> (length n) 10) (string= n "__LABELFN_" :end1 10))
          (pushnew (subseq n 10) calls :test #'string=))))
    (values exits calls)))

(defun %pfn-candidate-p (fdef scope-forms)
  "Can the local function FDEF be called only by name, with required parameters?"
  (let ((name (car fdef)))
    (and (symbolp name) name
         (labels-required-only-params-p (cadr fdef))
         (%symbol-only-in-operator-position-p name scope-forms))))

(defun %visible-pfn-entries (called)
  "The exit info (GS . BLOCKS) of the entries among CALLED (mangled names) that
   have one."
  (loop for e in (cstate-local-functions)
        when (and (eighth e) (member (first e) called :test #'string=))
          collect (eighth e)))

(defun %labels-pfn-plan (fn-defs body)
  "For a LABELS group: an alist (NAME . (GS . BLOCKS)) for the functions that take
   the exit protocol, or NIL."
  (let* ((cands '()) (facts '())
         ;; The names are in scope in the definitions, as they are when those are
         ;; compiled: the free variables of a body name the functions it calls.
         (fake (mapcar (lambda (f) (list (mangle-name (car f)) (gen-local "PFNPLAN") t nil nil nil (car f)))
                       fn-defs))
         (*cstate* (cstate-with *cstate*
                     +cs-local-functions+ (append fake (cstate-local-functions))
                     +cs-locals+ (append (compile-labels-build-new-locals fake) (cstate-locals))
                     +cs-boxed-vars+ (append (mapcar #'car (compile-labels-build-new-locals fake))
                                             (cstate-boxed-vars)))))
    (dolist (f fn-defs)
      (when (%pfn-candidate-p f (append (loop for g in fn-defs append (cddr g)) body))
        (multiple-value-bind (exits calls) (%pfn-fn-facts (cadr f) (cddr f))
          (push f cands)
          (push (list (car f) exits calls) facts))))
    (let ((exiting (loop for fa in facts when (second fa) collect (first fa))))
      (when exiting
        ;; A function that calls an exiting one hands its token on.
        (loop
          (let ((more (loop for fa in facts
                            when (and (not (member (first fa) exiting))
                                      (intersection (third fa)
                                                    (mapcar #'mangle-name exiting)
                                                    :test #'string=))
                              collect (first fa))))
            (if more (setf exiting (append more exiting)) (return))))
        (let ((blocks (remove-duplicates
                       (loop for fa in facts append (second fa)))))
          (loop for n in exiting
                collect (cons n (cons (let ((gs (make-symbol "PFN-EXIT")))
                                        (setf (get gs 'pfn-exit) t)
                                        gs)
                                      blocks))))))))

(defun %flet-pfn-info (fdef plan inl-plan body)
  "The exit info (GS . BLOCKS) when the FLET function FDEF takes the exit
   protocol, else NIL."
  (when (and (not plan) (not inl-plan) (%pfn-candidate-p fdef body))
    (multiple-value-bind (exits calls) (%pfn-fn-facts (cadr fdef) (cddr fdef))
      (let ((via (%visible-pfn-entries calls)))
        (when (or exits via)
          (let ((gs (make-symbol "PFN-EXIT")))
            (setf (get gs 'pfn-exit) t)
            (cons gs (remove-duplicates
                      (append exits (loop for v in via append (cdr v)))))))))))

(defun %pfn-wrap-body (name fn-body gs)
  "FN-BODY of the local function NAME with its forms inside the block GS."
  (let* ((b (%local-fn-block-body name fn-body))
         (doc (and (stringp (car b)) (cdr b) (list (car b)))))
    (multiple-value-bind (decls rest) (%split-leading-declares (if doc (cdr b) b))
      `(,@doc ,@decls (block ,gs ,@rest)))))

(defun %flet-free-specials (body)
  "BODY with the SPECIAL specifiers of its leading DECLAREs moved into a LOCALLY
   around the forms, so a free special declaration of an FLET/LABELS applies to
   the body only."
  (let ((specials '()) (kept '()) (rest body))
    (loop while (and (consp rest) (consp (car rest)) (eq (caar rest) 'declare))
          do (let ((others '()))
               (dolist (spec (cdar rest))
                 (if (and (consp spec) (eq (car spec) 'special))
                     (setf specials (append specials (cdr spec)))
                     (push spec others)))
               (when others (push `(declare ,@(nreverse others)) kept)))
             (pop rest))
    (if (null specials)
        body
        (append (nreverse kept)
                (list `(locally (declare (special ,@specials)) ,@rest))))))

(defun %flet-forwarder-p (def)
  "True when the FLET definition DEF is (name (&rest r) [(declare (dynamic-extent r))] (apply f r))
   with F an uninterned symbol (a temporary a macro made: nothing else assigns it) and R used
   nowhere else."
  (and (consp def) (symbolp (car def)) (car def)
       (consp (cdr def))
       (let ((ll (cadr def)))
         (and (consp ll) (eq (car ll) '&rest) (consp (cdr ll)) (null (cddr ll)) (symbolp (cadr ll))))
       (let* ((r (cadr (cadr def)))
              (forms (cddr def))
              (decls (loop while (and forms (consp (car forms)) (eq (caar forms) 'declare))
                           collect (pop forms))))
         (and (every (lambda (d)
                       (every (lambda (spec)
                                (and (consp spec) (eq (car spec) 'dynamic-extent)
                                     (equal (cdr spec) (list r))))
                              (cdr d)))
                     decls)
              (consp forms) (null (cdr forms))
              (%flet-forwarder-funs (car forms) r)))))

(defun %flet-forwarder-funs (call r)
  "The function temporaries of CALL when it is (apply F R) or (funcall F (apply G R)), F and G
   uninterned symbols other than R, as the list (F) or (F G); else NIL."
  (flet ((tmp-p (x) (and (symbolp x) x (null (symbol-package x)) (not (eq x r)))))
    (cond ((and (consp call) (eq (car call) 'apply) (= (length call) 3)
                (tmp-p (cadr call)) (eq (caddr call) r))
           (list (cadr call)))
          ((and (consp call) (eq (car call) 'funcall) (= (length call) 3)
                (tmp-p (cadr call))
                (consp (caddr call)) (eq (car (caddr call)) 'apply) (= (length (caddr call)) 3)
                (tmp-p (cadr (caddr call))) (eq (caddr (caddr call)) r))
           (list (cadr call) (cadr (caddr call)))))))

(defun %flet-mentions-function-p (name forms)
  "True when NAME occurs as (function NAME) or #'NAME anywhere in FORMS."
  (labels ((walk (x)
             (cond ((atom x) nil)
                   ((eq (car x) 'quote) nil)
                   ((and (eq (car x) 'function) (consp (cdr x)) (eq (cadr x) name)) t)
                   (t (or (walk (car x)) (walk (cdr x)))))))
    (some #'walk forms)))

(defun %flet-forwarders-rewrite (fn-defs body)
  "When every definition of the FLET is an APPLY forwarder, (apply F r) or (funcall F (apply G r))
   (see %FLET-FORWARDER-P), that is only
   called, never named by #', the FLET as a LET of the function values and a MACROLET whose
   calls are FUNCALLs: a call no longer builds a rest list for APPLY. NIL otherwise."
  (when (and fn-defs (every #'%flet-forwarder-p fn-defs)
             (notany (lambda (d) (%flet-mentions-function-p (car d) body)) fn-defs)
             (not (macrolet-shadowed-p 'apply)))
    (let* ((funs (mapcar (lambda (d) (%flet-forwarder-funs (car (last d)) (cadr (cadr d)))) fn-defs))
           ;; one variable per function temporary: (F) or (F G) for each definition
           (vars (mapcar (lambda (fs) (mapcar (lambda (f) (declare (ignore f)) (gensym "FWD")) fs)) funs))
           (names (mapcar #'car fn-defs))
           (body (mapcar (lambda (form)
                           (if (and (consp form) (eq (car form) 'declare))
                               ;; Declarations about the functions no longer apply to a macro.
                               (let ((specs (remove-if (lambda (spec)
                                                         (and (consp spec)
                                                              (member (car spec) '(inline notinline ftype dynamic-extent))
                                                              (some (lambda (x) (or (member x names :test #'eq)
                                                                                    (and (consp x) (member (cadr x) names :test #'eq))
                                                                                    (and (consp x) (consp (cdr x)) (consp (cddr x))
                                                                                         (some (lambda (n) (member n names :test #'eq)) (cddr x)))))
                                                                    (cdr spec))))
                                                       (cdr form))))
                                 (and specs `(declare ,@specs)))
                               form))
                         body))
           (body (remove nil body)))
      `(let ,(loop for vs in vars for fs in funs append (mapcar #'list vs fs))
         (macrolet ,(loop for vs in vars for n in names
                          collect (if (cdr vs)
                                      ;; (funcall F (apply G r)): the call is (funcall F (funcall G args...))
                                      `(,n (&rest args)
                                           (list 'funcall ',(first vs) (list* 'funcall ',(second vs) args)))
                                      `(,n (&rest args) (list* 'funcall ',(first vs) args))))
           ,@body)))))

(defun %local-ftype (name body)
  "The (ARG-TYPES . RET-TYPE) an FTYPE declaration among the leading declarations
   of BODY gives the local function NAME, or NIL."
  (dolist (form body nil)
    (unless (and (consp form) (eq (car form) 'declare)) (return nil))
    (dolist (spec (cdr form))
      (when (and (consp spec) (eq (car spec) 'ftype)
                 (consp (cdr spec)) (consp (cddr spec))
                 (member name (cddr spec) :test #'eq))
        (let ((type (cadr spec)))
          (when (and (consp type) (eq (car type) 'function)
                     (consp (cdr type)) (listp (cadr type)))
            (return-from %local-ftype
              (cons (cadr type) (%single-value-type (car (cddr type)))))))))))

(defun %local-typed-specs (name params fn-body body)
  "The (ARG-SPECS . RET-SPEC) a local function NAME with required PARAMS can
   take, from an FTYPE declaration among the leading declarations of BODY, or
   from the parameter declarations and the inferred return type of FN-BODY.
   Else NIL."
  (when (and name (symbolp name) params
             (labels-required-only-params-p params)
             (<= (length params) 6))
    (let* ((ftype (%local-ftype name body))
           (arg-types (if ftype
                          (car ftype)
                          (mapcar (lambda (p) (%declared-param-type p fn-body)) params)))
           (ret-type (if ftype
                         (cdr ftype)
                         (infer-body-return-type fn-body (mangle-name name) name))))
      (when (and (or ftype (every #'identity arg-types))
                 ret-type
                 (= (length arg-types) (length params))
                 (notany (lambda (a) (member a lambda-list-keywords)) arg-types))
        (let* ((raw-args (mapcar #'%typed-kind-spec arg-types))
               (raw-ret (%typed-kind-spec ret-type)))
          (when (or raw-ret (some #'identity raw-args))
            (cons (mapcar (lambda (s) (or s (list :object))) raw-args)
                  (or raw-ret (list :object)))))))))

(defun compile-flet (fn-defs body)
  "Compile (flet ((name (params) body...) ...) body...).
   Tries the capture-lifting path first (see %LIFT-CAPTURES); a call site that
   cannot reach the original binding throws back here and the ordinary closure
   path runs instead."
  (setf body (%flet-free-specials body))
  (let ((fwd (%flet-forwarders-rewrite fn-defs body)))
    (when fwd (return-from compile-flet (compile-form fwd))))
  (let ((plans (mapcar (lambda (f) (%lift-plan f body)) fn-defs)))
    (if (notany #'identity plans)
        (%compile-flet-1 fn-defs body nil)
        (let* ((tag (list '#:flet-lift))
               (result (catch tag (%compile-flet-1 fn-defs body (cons tag plans)))))
          (if (eq result :lift-aborted)
              (%compile-flet-1 fn-defs body nil)
              result)))))

(defun %compile-flet-1 (fn-defs body lift)
  "One compile of an FLET. LIFT is NIL for the ordinary closure path, or
   (TAG . PLANS) with one plan per definition (NIL where that definition is not
   being lifted)."
  (let ((fn-instrs '())
        (new-local-fns '())
        (new-locals '())
        (tag (car lift))
        (plans (cdr lift))
        ;; The names this body declared INLINE. Read here rather than at the
        ;; call site: the declaration is about the binding, and the plan it
        ;; enables has to snapshot the environment the definition sits in.
        (inline-names (%implicit-inline-names fn-defs body t)))
    ;; Compile each function definition in OUTER scope (flet functions can't see each other)
    (dolist (fdef fn-defs)
      (let* ((name (car fdef))
             (plan (pop plans))
             (caps (second plan))
             ;; The captured variables become extra required parameters, keeping
             ;; their own names so the body reads them without being rewritten.
             (params (if plan (append (cadr fdef) (mapcar #'car caps)) (cadr fdef)))
             (fn-body (if plan
                            (%lift-capture-declarations caps (cddr fdef))
                            (cddr fdef)))
             (name-str (mangle-name name))
             (key (gen-local name-str))
             ;; The 6th element of the entry is the inline plan: present only
             ;; where this body declared this function INLINE and the definition
             ;; can actually be substituted (MAKE-LOCAL-INLINE-PLAN). Built from
             ;; the SOURCE lambda list and body, not the lifted ones: capture
             ;; lifting is about the closure this may end up not needing.
             (inl-plan (let ((plan (and (member name inline-names :test #'eq)
                                        (make-local-inline-plan name (cadr fdef) (cddr fdef)))))
                         ;; A &REST plan is only for calls in the function's own code: from inside
                         ;; a closure the free-variable analysis does not see what the substituted
                         ;; body reads, and a refused substitution there has nothing to call.
                         (and plan
                              (not (and (nth 7 plan) (%calls-inside-lambda-p name body)))
                              plan)))
             (pfn (%flet-pfn-info fdef plan inl-plan body))
             (typed-specs (and (null plan)
                               (%local-typed-specs name (cadr fdef) (cddr fdef) body)))
             (typed-key (and typed-specs (gen-local "FTYPED"))))
        ;; Compile the lambda (in current scope, not extended)
        ;; CL spec: flet creates an implicit block named after the function
        ;; ((setf sym) names: block sym).
        (flet ((compile-the-lambda ()
                 (let ((*lift-block-tags* (if plan (cstate-block-tags) nil))
                       (*lifted-siblings*
                         (and plan
                              (loop for c in caps
                                    for e = (%lifted-sibling-entry (car c))
                                    when e collect (cons (car c) e))))
                       (*local-typed-entry-request*
                         (and typed-specs
                              (list name-str name typed-key typed-specs :flet))))
                   (compile-lambda params (if pfn
                                              (%pfn-wrap-body name fn-body (car pfn))
                                              (%local-fn-block-body name fn-body))))))
          ;; A definition that may be inlined away is compiled LATER, and only if
          ;; the body turns out to still reach the binding. Not merely dropped
          ;; after the fact: compiling a closure that contains a RETURN-FROM out
          ;; of an enclosing block is what tells that block it needs a tag and a
          ;; try/filter, and throwing the instructions away afterwards does not
          ;; take the flag back. Compiled and discarded, the inlined escape still
          ;; costs its block the 32-byte tag it no longer needs.
          (push (if inl-plan
                    (list key #'compile-the-lambda nil)
                    (list key nil `((:declare-local ,key "LispObject")
                                    ,@(compile-the-lambda)
                                    (:stloc ,key))))
                fn-instrs)
          (push (list name-str key nil (and plan caps) (and plan tag) inl-plan name pfn)
                new-local-fns)
          ;; Track in *locals* so closures can capture flet functions, under
          ;; the __LABELFN_ prefix only, as LABELS does: CL is a Lisp-2, and an
          ;; entry under the plain name would be read as the variable of that
          ;; name. The free var analysis detects __LABELFN_ entries in function
          ;; position and in #'name (see find-free-vars-expr), and
          ;; compile-closure-body prefers it.
          (when (local-fn-block-name name)
            (push (cons (%labelfn-local-sym (mangle-name name)) key)
                  new-locals)))))
    ;; Compile body with extended local-functions AND locals.
    ;; Also track flet source defs so compile-defmacro can wrap its eval
    ;; with flet bindings (e.g. SBCL macros.lisp wraps defmacro in flet).
    (let* ((new-local-fns (nreverse new-local-fns))
           (new-locals (nreverse new-locals))
           (plans (remove nil (mapcar (lambda (e) (nth 5 e)) new-local-fns)))
           (body-instrs
             (flet ((compile-body ()
                      (let ((*cstate* (cstate-with *cstate*
                                        +cs-local-functions+ (append new-local-fns
                                                                     (cstate-local-functions))
                                        +cs-locals+ (append new-locals (cstate-locals))))
                            (*lexical-decl-frames* (%push-decl-frame :flet fn-defs body))
                            (*compile-time-flet-defs* (append fn-defs *compile-time-flet-defs*)))
                        ;; A name that is a macro out here is a function in the body, which
                        ;; a macro's &ENVIRONMENT has to show (see *LEXICAL-OPERATORS*).
                        ;; LABELS binds this around its definitions too, in COMPILE-LABELS.
                        (let ((shadows (%flet-macro-shadows fn-defs)))
                          (if shadows
                              (let ((*lexical-operators* (%flet-lexical-operators shadows))
                                    (*macroexpand-scope* (cons fn-defs *macroexpand-scope*)))
                                (compile-progn body))
                              (compile-progn body))))))
               (let ((instrs (compile-body)))
                 (if (and (not *local-inline-capped*)
                          (some (lambda (p) (> (car (nth 6 p)) *local-inline-call-limit*))
                                plans)
                          (%sil-past-jit-limits-p instrs))
                     (let ((*local-inline-capped* t))
                       (dolist (p plans) (setf (car (nth 6 p)) 0))
                       (compile-body))
                     instrs)))))
      ;; Back in the outer environment, which is where a deferred definition has
      ;; to be compiled: an FLET function cannot see the bindings this form makes.
      (append
       ;; An inline-declared function whose local never appears in the compiled
       ;; body was substituted at every call site, and nothing else reached the
       ;; binding -- #'f as a value, a closure capturing it, a call the
       ;; substitution refused all put the local back in. Never compiling it is
       ;; the difference between an inlined escape that still pays for its
       ;; closure and one that costs nothing.
       (loop for entry in (nreverse fn-instrs)
             for key = (first entry)
             for deferred = (second entry)
             append (cond ((null deferred) (third entry))
                          ((%instr-tree-contains-symbol-p body-instrs key)
                           `((:declare-local ,key "LispObject")
                             ,@(funcall deferred)
                             (:stloc ,key)))
                          (t nil)))
       body-instrs))))

(defun labels-required-only-params-p (params)
  "Return T if PARAMS is a required-only lambda list with no &optional/&key/&rest/&aux."
  (not (some (lambda (p) (member p '(&optional &key &rest &aux &allow-other-keys)))
             params)))

;;; --- Speculative labels-self-TCO acceptance scan ---
;;; compile-labels-boxed speculatively compiles a single self-recursive labels
;;; function through the direct+TCO path (see *labels-direct-speculation*). The
;;; generated instruction tree is accepted ONLY when both scans pass, so the
;;; failure mode is always "fall back to the closure path", never a miscompile.

(defun %instr-tree-contains-symbol-p (tree sym)
  "T if the interned symbol SYM (a labels box-key from gen-local) appears
   anywhere in the instruction TREE. Any occurrence means the box was actually
   referenced (as a value / non-tail call / #'g), so the direct compile is not
   self-contained; scan (a)."
  (cond ((eq tree sym) t)
        ;; A (:load-const OBJ) literal is data and may be circular.
        ((and (consp tree) (eq (car tree) :load-const)) nil)
        ((consp tree)
         (or (%instr-tree-contains-symbol-p (car tree) sym)
             (%instr-tree-contains-symbol-p (cdr tree) sym)))
        (t nil)))

(defun %tco-loop-target (instr)
  "If INSTR is a (:br L) / (:leave L) to a TCO loop label (TCOLOOP* or LMTCO*),
   return L, else NIL."
  (and (consp instr)
       (member (car instr) '(:br :leave))
       (let ((tgt (cadr instr)))
         (and (stringp tgt)
              (or (and (>= (length tgt) 7) (string= tgt "TCOLOOP" :end1 7))
                  (and (>= (length tgt) 5) (string= tgt "LMTCO" :end1 5)))
              tgt))))

(defun %instr-list-tco-orphan-free-p (instrs)
  "Scan ONE instruction list: after a TCO-loop branch, until the next
   (:label ...), only :br / :leave / :ret may appear. Anything else is dead code
   stranded by a TCO rewrite (e.g. an intrinsic call whose result was discarded
   because its argument tail-recursed); reject. Scan (b)."
  (let ((in-dead nil))
    (dolist (instr instrs t)
      (cond
        ((and (consp instr) (eq (car instr) :label))
         (setq in-dead nil))
        (in-dead
         (unless (and (consp instr) (member (car instr) '(:br :leave :ret)))
           (return nil)))
        ((%tco-loop-target instr)
         (setq in-dead t))))))

(defun %instr-nested-body (instr)
  "The nested :body instruction list of a make-function/-direct/closure op, or
   NIL. Restricted to those ops so GETF never touches a non-plist instruction
   like (:ldc-i4 0)."
  (when (consp instr)
    (cond ((eq (car instr) :make-typed-function-direct)
           (getf (cddr instr) :body))
          ((member (car instr)
                   '(:make-function :make-function-direct :make-closure))
           (getf (cdr instr) :body)))))

(defun %instr-tree-tco-orphan-free-p (instrs)
  "Apply %instr-list-tco-orphan-free-p to INSTRS and recursively to every nested
   :body instruction list (each nested make-function/-direct/closure is its own
   method)."
  (and (%instr-list-tco-orphan-free-p instrs)
       (every (lambda (instr)
                (let ((body (%instr-nested-body instr)))
                  (or (not (consp body))
                      (%instr-tree-tco-orphan-free-p body))))
              instrs)))

(defun labels-direct-speculation-acceptable-p (instrs box-key)
  "T iff INSTRS is a single :make-function-direct whose body is provably safe for
   labels self-TCO: it took the direct path, references BOX-KEY nowhere (scan a),
   and strands no orphan code after a TCO branch (scan b)."
  (and (consp instrs)
       (null (cdr instrs))
       (consp (car instrs))
       (member (caar instrs) '(:make-function-direct :make-typed-function-direct))
       (not (%instr-tree-contains-symbol-p instrs box-key))
       (%instr-tree-tco-orphan-free-p instrs)))

(defun compile-labels (fn-defs body)
  "Compile (labels ((name (params) body...) ...) body...).
   When all functions have the same required-only arity (>= 2 fns), uses a dispatch
   loop for mutual tail call optimization. Otherwise uses boxed closures."
  (setf body (%flet-free-specials body))
  (let ((shadows (%flet-macro-shadows fn-defs))
        (*lexical-decl-frames* (%push-decl-frame :flet fn-defs body)))
    (if shadows
        ;; A LABELS name that is a macro out here is a function both in the body
        ;; and in the definitions (see *LEXICAL-OPERATORS*). Not routed through
        ;; COMPILE-FLET, whose definitions are outside the binding's scope.
        (let ((*lexical-operators* (%flet-lexical-operators shadows))
              (*macroexpand-scope* (cons fn-defs *macroexpand-scope*)))
          (compile-labels-boxed fn-defs body))
        (compile-labels-1 fn-defs body))))

(defun compile-labels-1 (fn-defs body)
  "COMPILE-LABELS when no definition hides a macro."
  (let ((n-fns (length fn-defs)))
    (cond
      ;; One function that never names itself is an FLET: nothing can see the
      ;; binding the box exists for. Routing it there is what lets capture
      ;; lifting reach it, and the box it drops is an allocation of its own.
      ((and (= n-fns 1)
            (symbolp (car (first fn-defs)))
            (%labels-self-free-p (car (first fn-defs)) (cddr (first fn-defs))))
       ;; The walk sees the source only; a macro in the definition can still
       ;; expand into a self-call (see *LABELS-DEMOTED*). Such a call throws
       ;; back here and the binding is built after all.
       (let* ((tag (list '#:labels-demote))
              (result (let ((*labels-demoted* (acons (car (first fn-defs)) tag
                                                     *labels-demoted*)))
                        (catch tag (compile-flet fn-defs body)))))
         (if (eq result :labels-demote-aborted)
             (compile-labels-boxed fn-defs body)
             result)))
      ((and (= n-fns 1)
            (eq *in-tail-position* t)
            (not *in-try-block*)
            (%labels-loop-call (first fn-defs) body)
            (%compile-labels-as-loop (first fn-defs) (%labels-loop-call (first fn-defs) body))))
      ((and (>= n-fns 2) (%labels-inline-nest-order fn-defs body))
       (let* ((tag (list '#:labels-demote))
              (result (let ((*labels-demoted*
                              (append (mapcar (lambda (f) (cons (car f) tag)) fn-defs)
                                      *labels-demoted*)))
                        (catch tag
                          (compile-expr
                           (%labels-as-nested-flets
                            (%labels-inline-nest-order fn-defs body) body))))))
         (if (eq result :labels-demote-aborted)
             (compile-labels-1-closures fn-defs body)
             result)))
      (t (compile-labels-1-closures fn-defs body)))))

;; A LABELS of one function F whose body is one call of F, compiled where the
;; call is in tail position: F's body runs in this method as a loop, with F's
;; parameters bound like a LET and each tail self-call storing the next
;; arguments into them and branching back. No closure is made.
(defun %labels-loop-call (fdef body)
  "The call (F ARG...) when BODY is that one form, F the function FDEF defines
   with a lambda list of as many required lexical parameters, and F not named
   in the arguments."
  (let ((name (car fdef)) (params (cadr fdef)))
    (and (symbolp name) name
         (listp params)
         (labels-required-only-params-p params)
         (every (lambda (p) (and (symbolp p) p (not (global-special-p p)))) params)
         (consp body) (null (cdr body))
         (consp (car body)) (eq (caar body) name)
         (= (length (cdar body)) (length params))
         (not (%tree-mentions-p (cdar body) (list name)))
         (car body))))

;; Walked before the loop is compiled, so the common shape that cannot be one
;; (a self-call as an argument of a standard function: (+ (fib ..) (fib ..)))
;; is not compiled twice. Anything else that is not a tail call is found by the
;; compile itself.
(defun %self-call-in-argument-p (name forms)
  "True when FORMS call NAME as an argument of a standard function, or name
   #'NAME."
  (labels ((walk (form tail)
             (when (consp form)
               (let ((head (car form)))
                 (cond
                   ((eq head 'quote) nil)
                   ((eq head 'function)
                    (let ((f (cadr form)))
                      (or (eq f name)
                          (and (consp f) (eq (car f) 'lambda)
                               (walk-list (cddr f) nil)))))
                   ((eq head name)
                    (or (not tail) (walk-list (cdr form) nil)))
                   ((and (symbolp head)
                         (eq (symbol-package head) (find-package "COMMON-LISP"))
                         (fboundp head)
                         (not (macro-function head))
                         (not (special-operator-p head)))
                    (walk-list (cdr form) nil))
                   (t (walk-list (cdr form) tail))))))
           (walk-list (forms tail)
             (do ((r forms (cdr r)))
                 ((not (consp r)) nil)
               (when (walk (car r) tail) (return t)))))
    (walk-list forms t)))

;; A LABELS of one self-tail-recursive function whose body is one call of it, in a
;; place the loop form above cannot be used (not the tail of the function): rewritten
;; into BLOCK / TAGBODY / GO over fresh LET bindings, so no closure is made.
(defun %labels-tail-loop-form (fdef call)
  "The form that does the same as the LABELS of FDEF with the body CALL, with the
   self-calls in tail position of the function turned into a jump back, or NIL when
   the function names itself anywhere else, or has a parameter that is special."
  (let ((name (car fdef)) (params (cadr fdef)))
    (unless (and (symbolp name) name (listp params)
                 (labels-required-only-params-p params)
                 (every (lambda (p) (and (symbolp p) p (not (global-special-p p)))) params))
      (return-from %labels-tail-loop-form nil))
    (let* ((fbody (cddr fdef))
           (fbody (if (and (stringp (car fbody)) (cdr fbody)) (cdr fbody) fbody))
           (decls (loop for f in fbody while (and (consp f) (eq (car f) 'declare)) collect f))
           (forms (nthcdr (length decls) fbody))
           (n (length params))
           (temps (loop for p in params collect (gensym (symbol-name p))))
           (top (gensym "LOOP-TOP")) (out (gensym "LOOP-OUT")))
      (when (some (lambda (d)
                    (some (lambda (spec) (and (consp spec) (eq (car spec) 'special)))
                          (cdr d)))
                  decls)
        (return-from %labels-tail-loop-form nil))
      (labels ((bail () (return-from %labels-tail-loop-form nil))
               ;; NAME used as a function or a value anywhere in X, outside QUOTE and
               ;; outside the block name of a RETURN-FROM.
               (uses-p (x)
                 (cond ((eq x name) t)
                       ((not (consp x)) nil)
                       ((eq (car x) 'quote) nil)
                       ((and (eq (car x) 'return-from) (eq (cadr x) name) (consp (cdr x)))
                        (uses-p (cddr x)))
                       (t (do ((r x (cdr r)))
                              ((not (consp r)) (uses-p r))
                            (when (uses-p (car r)) (return t))))))
               (special-decl-p (body)
                 (loop for f in body
                       while (and (consp f) (eq (car f) 'declare))
                       thereis (some (lambda (spec) (and (consp spec) (eq (car spec) 'special)))
                                     (cdr f))))
               (body-tail (body depth)
                 ;; BODY is a list of forms (declarations first); the last is in tail position.
                 (let ((last-cell (last body)))
                   (loop for cell on body
                         collect (cond ((and (consp (car cell)) (eq (caar cell) 'declare)) (car cell))
                                       ((eq cell last-cell) (tail (car cell) depth))
                                       (t (when (uses-p (car cell)) (bail)) (car cell))))))
               (tail (x depth)
                 (cond
                   ((not (consp x)) x)
                   ((eq (car x) name)
                    (when (or (/= (length (cdr x)) n) (uses-p (cdr x))) (bail))
                    `(progn (psetq ,@(loop for tmp in temps for a in (cdr x) append (list tmp a)))
                            (go ,top)))
                   ((eq (car x) 'quote) x)
                   ((eq (car x) 'if)
                    (when (or (not (consp (cdr x))) (uses-p (cadr x))) (bail))
                    `(if ,(cadr x) ,(tail (caddr x) depth)
                         ,@(when (cdddr x) (list (tail (cadddr x) depth)))))
                   ((member (car x) '(progn locally))
                    ;; A tail call under a special binding or declaration is no tail call:
                    ;; the binding is still in force while the callee runs.
                    (when (and (eq (car x) 'locally) (special-decl-p (cdr x))) (bail))
                    `(,(car x) ,@(body-tail (cdr x) depth)))
                   ((member (car x) '(let let*))
                    (when (or (not (consp (cdr x))) (uses-p (cadr x))
                              (not (listp (cadr x)))
                              (some (lambda (b) (let ((v (if (consp b) (car b) b)))
                                                  (or (not (symbolp v)) (global-special-p v))))
                                    (cadr x))
                              (special-decl-p (cddr x)))
                      (bail))
                    `(,(car x) ,(cadr x) ,@(body-tail (cddr x) depth)))
                   ((and (symbolp (car x)) (car x)
                         (< depth 64)
                         (not (%lexical-function-p (car x)))
                         (or (find-macro-expander (car x))
                             (macro-function (car x))))
                    (let* ((expander (find-macro-expander (car x)))
                           (exp (cond ((null expander)
                                       ;; WHEN, COND, AND ... the compiler handles itself:
                                       ;; their standard expansion is what they mean.
                                       (funcall (macro-function (car x)) x nil))
                                      ((%global-macro-takes-environment-p (car x) expander)
                                       (%walker-macroexpand-env x expander :none))
                                      (t (%walker-macroexpand x expander :none)))))
                      (if (and exp (not (equal exp x)))
                          (tail exp (1+ depth))
                          (progn (when (uses-p x) (bail)) x))))
                   (t (when (uses-p x) (bail)) x))))
        (when (uses-p (cdr call)) (bail))
        (let* ((new-forms (body-tail forms 0))
               (new-forms (if (%forms-may-return-from-p name forms)
                              `((block ,name ,@new-forms))
                              new-forms)))
          `(let ,(mapcar #'list temps (cdr call))
             (block ,out
               (tagbody ,top
                  (return-from ,out
                    (let ,(mapcar #'list params temps)
                      ,@decls
                      ,@new-forms))))))))))

(defun %compile-labels-tail-loop (fdef body)
  "The instructions of the LABELS of the one definition FDEF with BODY as the loop
   of %LABELS-TAIL-LOOP-FORM, or NIL when the function is not of that shape (or a
   macro hid a call of it: the compile then throws back and the closure is made)."
  (let* ((call (%labels-loop-call fdef body))
         (form (and call (%labels-tail-loop-form fdef call))))
    (when form
      (let* ((tag (list '#:labels-demote))
             (result (let ((*labels-demoted* (acons (car fdef) tag *labels-demoted*)))
                       (catch tag (compile-expr form)))))
        (and (not (eq result :labels-demote-aborted)) result)))))

(defun %compile-labels-as-loop (fdef call)
  "The instructions of the LABELS with the one definition FDEF and the body CALL
   as a loop (see %LABELS-LOOP-CALL), or NIL when that is not possible: a
   parameter declared special, a parameter a closure captures (each call needs
   its own binding), a slot of a kind a tail call cannot store, or a reference
   to F left that is not a tail self-call."
  (destructuring-bind (name params &rest fbody) fdef
    (when (and (stringp (car fbody)) (cdr fbody))
      (setf fbody (cdr fbody)))
    (let* ((decls (loop for f in fbody while (and (consp f) (eq (car f) 'declare)) collect f))
           (forms (nthcdr (length decls) fbody)))
      (when (%self-call-in-argument-p name forms)
        (return-from %compile-labels-as-loop nil))
      (when (some (lambda (d)
                    (some (lambda (spec) (and (consp spec) (eq (car spec) 'special)))
                          (cdr d)))
                  decls)
        (return-from %compile-labels-as-loop nil))
      (let* ((name-str (mangle-name name))
             (key (gen-local name-str))
             (label (gen-label "LABELSLOOP"))
             (entry (list name-str key t nil nil nil name))
             (forms (if (%forms-may-return-from-p name forms)
                        `((block ,name ,@forms))
                        forms))
             ;; Never compiled: it tells the binding analyses that the loop
             ;; assigns every parameter, with values nothing is known about.
             (assigned `(if nil (setq ,@(loop for p in params
                                              append (list p (list (gensym "LOOPARG")))))))
             ;; The checks are worked out without ASSIGNED: the loop's own
             ;; stores go through them again or through a proven argument.
             (body (let* ((checked (insert-simple-decl-checks (append decls forms) params))
                          (n (- (length checked) (length forms))))
                     (append (subseq checked 0 n) (list assigned) forms)))
             (tag (list '#:labels-loop))
             (instrs
               (catch tag
                 (let* ((new-locals (compile-labels-build-new-locals (list entry)))
                        (*cstate* (cstate-with *cstate*
                                    +cs-local-functions+ (cons entry (cstate-local-functions))
                                    +cs-locals+ (append new-locals (cstate-locals))
                                    +cs-boxed-vars+ (append (mapcar #'car new-locals)
                                                            (cstate-boxed-vars)))))
                   (compile-let
                    (mapcar #'list params (cdr call)) body nil
                    (lambda (real-body)
                      (let ((entries (loop for p in params
                                           for k = (lookup-local p)
                                           collect (cons k (boxed-var-p p)))))
                        (when (some (lambda (e)
                                      (let ((k (car e)))
                                        (or (null k) (cdr e)
                                            (member k (cstate-u64-locals) :test #'equal)
                                            (assoc k (cstate-simd-locals) :test #'equal)
                                            (member k (cstate-native-decimal-locals) :test #'equal)
                                            (member k (cstate-native-char-locals) :test #'equal))))
                                    entries)
                          (throw tag :abort))
                        (let ((*cstate* (cstate-with *cstate*
                                          +cs-tco-self-name+ name-str
                                          +cs-tco-self-symbol+ name
                                          +cs-tco-local-fn-key+ key
                                          +cs-tco-loop-label+ label
                                          +cs-tco-checked+ nil
                                          +cs-tco-param-entries+ entries
                                          +cs-tco-key-shared+ nil
                                          +cs-tco-in-try-catch+ nil
                                          +cs-tco-leave-instrs+ nil
                                          +cs-labels-mutual-tco+ nil
                                          +cs-self-fn-local+ nil
                                          +cs-typed-self+ nil
                                          +cs-native-self-name+ nil)))
                          `((:label ,label)
                            ,@(compile-progn (remove assigned real-body :test #'eq)))))))))))
        (and (not (eq instrs :abort))
             (not (%instr-tree-contains-symbol-p instrs key))
             instrs)))))

(defun compile-labels-1-closures (fn-defs body)
  (let ((first-arity (length (cadr (first fn-defs)))))
    (when (null (cdr fn-defs))
      ;; One self-tail-recursive function called once: a loop, no closure.
      (let ((loop-instrs (%compile-labels-tail-loop (first fn-defs) body)))
        (when loop-instrs
          (return-from compile-labels-1-closures loop-instrs))))
    (if (and (>= (length fn-defs) 2)
             (every (lambda (f) (labels-required-only-params-p (cadr f))) fn-defs)
             (every (lambda (f) (= (length (cadr f)) first-arity)) fn-defs))
        (compile-labels-mutual-tco fn-defs body first-arity)
        (compile-labels-boxed fn-defs body))))

(defun %labels-group-refs (fdef names)
  "The members of NAMES the definition FDEF names anywhere in its lambda list or
   body, outside QUOTE; its own name only where it is not a RETURN-FROM's block."
  (let ((self (car fdef)) (found '()))
    (labels ((walk (x)
               (cond ((and (symbolp x) (member x names :test #'eq))
                      (pushnew x found))
                     ((not (consp x)) nil)
                     ((eq (car x) 'quote) nil)
                     ((and (eq (car x) 'return-from) (eq (cadr x) self)
                           (consp (cdr x)))
                      (walk (cddr x)))
                     (t (do ((r x (cdr r)))
                            ((not (consp r)) (walk r))
                          (walk (car r)))))))
      (walk (cdr fdef)))
    found))

(defun %labels-group-refs-expanded (fdef names)
  "%LABELS-GROUP-REFS on the macroexpansion of FDEF's body: the members of NAMES the
   definition calls through a macro (a MACROLET's or a global one) as well as the
   ones it names in its source. A call hidden in a macro, such as a PASSERT that
   expands to a call of PARSE-ERROR, is a dependency the order of the nest has to
   respect, or the first expansion that makes the call finds the callee not yet
   bound and the whole group is demoted to closures. The expansions are the ones
   the walks and the compiler memoize (CACHED-MACROEXPAND), so each macro still runs
   once. Inside a MACROLET, SYMBOL-MACROLET, FLET or LABELS of the body nothing is
   expanded: a local definition there may hide a macro of the same name."
  (let ((self (car fdef)) (found '()) (budget 100000))
    (labels ((note (x) (pushnew x found))
             (walk-list (x depth expand)
               (do ((r x (cdr r)))
                   ((not (consp r)) (walk r depth expand))
                 (walk (car r) depth expand)))
             (walk (x depth expand)
               (cond ((and (symbolp x) (member x names :test #'eq)) (note x))
                     ((not (consp x)) nil)
                     ((<= (decf budget) 0) (return-from %labels-group-refs-expanded :budget))
                     ((eq (car x) 'quote) nil)
                     ((and (eq (car x) 'return-from) (eq (cadr x) self) (consp (cdr x)))
                      (walk-list (cddr x) depth expand))
                     ((member (car x) '(macrolet symbol-macrolet flet labels))
                      (walk-list x depth nil))
                     ((and expand
                           (symbolp (car x)) (car x)
                           (not (member (car x) names :test #'eq))
                           (< depth *macro-expand-depth-limit*)
                           (not (%lexical-function-p (car x)))
                           (find-macro-expander (car x)))
                      (let* ((expander (find-macro-expander (car x)))
                             (exp (if (%global-macro-takes-environment-p (car x) expander)
                                      (%walker-macroexpand-env x expander :none)
                                      (%walker-macroexpand x expander :none))))
                        (if (and exp (not (equal exp x)))
                            (walk exp (1+ depth) expand)
                            (walk-list x depth expand))))
                     (t (walk-list x depth expand)))))
      (walk-list (cdr fdef) 0 t))
    found))

(defun %labels-inline-nest-order (fn-defs body)
  "FN-DEFS ordered so that each definition names only the ones before it, when
   all are symbol-named, none shadows a local function, and none reaches itself
   or a later one (no recursion, direct or mutual). Else NIL. In that order the
   LABELS is a nest of FLETs: it can substitute a call, and it builds no group of
   closures and boxes on entry, which a LABELS of several functions does."
  (let ((names (mapcar #'car fn-defs)))
    (when (and (every #'symbolp names)
               (= (length names) (length (remove-duplicates names)))
               (notany #'local-function-entry names))
      (let ((deps (mapcar (lambda (f)
                            (cons f (let ((expanded (%labels-group-refs-expanded f names)))
                                      (if (listp expanded)
                                          (union (%labels-group-refs f names) expanded :test #'eq)
                                          (%labels-group-refs f names)))))
                          fn-defs))
            (placed '())
            (order '()))
        (loop while deps
              do (let ((next (find-if (lambda (d)
                                        (every (lambda (n) (member n placed :test #'eq))
                                               (cdr d)))
                                      deps)))
                   (unless next (return-from %labels-inline-nest-order nil))
                   (push (car (car next)) placed)
                   (push (car next) order)
                   (setf deps (remove next deps :test #'eq))))
        (nreverse order)))))

(defun %labels-as-nested-flets (order body)
  "The FLET nest for the LABELS body BODY with definitions ORDER. INLINE,
   NOTINLINE and FTYPE declarations of a member go right after its own FLET, so
   they also cover the definitions after it, as they cover all of them in a
   LABELS; the other declarations stay with BODY."
  (let ((names (mapcar #'car order))
        (per-name (make-hash-table :test #'eq))
        (rest-decls '())
        (forms body))
    (loop while (and (consp forms) (consp (car forms)) (eq (caar forms) 'declare))
          do (dolist (spec (cdr (pop forms)))
               (if (and (consp spec) (member (car spec) '(inline notinline ftype)))
                   (let* ((ftype-p (eq (car spec) 'ftype))
                          (fns (if ftype-p (cddr spec) (cdr spec)))
                          (head (if ftype-p (list 'ftype (cadr spec)) (list (car spec))))
                          (others (remove-if (lambda (f) (member f names :test #'eq)) fns)))
                     (dolist (f fns)
                       (when (member f names :test #'eq)
                         (push (append head (list f)) (gethash f per-name))))
                     (when others (push (append head others) rest-decls)))
                   (push spec rest-decls))))
    (let ((inner (if rest-decls
                     `((declare ,@(nreverse rest-decls)) ,@forms)
                     forms)))
      (dolist (fdef (reverse order) (car inner))
        (let ((own (gethash (car fdef) per-name)))
          (setf inner
                `((flet (,fdef)
                    ,@(when own `((declare ,@(reverse own))))
                    ,@inner))))))))

(defun %labels-group-closed-p (fn-compile-list)
  "T when no function of a LABELS group captures anything but the group's own
   boxes: the closures the group builds are then the same on every entry, and
   COMPILE-LABELS-BOXED can build them once. Uses the free-variable analysis
   that decides whether a LAMBDA needs an environment at all, so it answers
   what that decision answers. Called with the group's boxes in scope."
  (let ((own (mapcar (lambda (e) (%labelfn-local-sym (mangle-name (first e))))
                     fn-compile-list)))
    (every (lambda (e)
             (let* ((name (first e)) (params (second e))
                    (body (%local-fn-block-body name (third e))))
               (every (lambda (v) (member v own :test #'eq))
                      (remove-if #'global-special-p
                                 (find-free-vars-with-defaults params body)))))
           fn-compile-list)))

(defun compile-labels-boxed (fn-defs body)
  "Compile (labels ...) using boxed closures (no mutual-TCO optimization).
   A group whose functions capture nothing but each other builds its closures
   once, the first time the form runs (the :ONCE instruction), and every entry
   reuses them: they are the same closures each time, and building them was an
   allocation of a function object, a delegate and an environment per function
   per entry."
  (let ((outer-cstate *cstate*)
        (box-instrs '())
        (new-local-fns '())
        (fn-compile-list '())
        (pfn-plan (and (not (eq fn-defs *labels-once-inner*))
                       (%labels-pfn-plan fn-defs body))))
    ;; Phase 1: Allocate boxes for all function names
    (dolist (fdef fn-defs)
      (let* ((name (car fdef))
             (pfn (cdr (assoc name pfn-plan :test #'eq)))
             (name-str (mangle-name name))
             (key (gen-local name-str)))
        (setf box-instrs
              (append box-instrs
                      `((:declare-local ,key "LispObject[]")
                        (:ldc-i4 1) (:newarr "LispObject")
                        (:stloc ,key))))
        (push (list name-str key t nil nil nil name pfn) new-local-fns)
        (push (list name (cadr fdef) (cddr fdef) key pfn) fn-compile-list)))
    (setf new-local-fns (nreverse new-local-fns))
    (setf fn-compile-list (nreverse fn-compile-list))
    ;; Phase 2: Compile each function body in scope of ALL labels names
    (let* (;; Also make boxes available as locals for capture (only symbol names).
           ;; CL is a Lisp-2: function and variable namespaces are separate.
           ;; Always use __LABELFN_ prefix so labels boxes and let variables with
           ;; the same name can coexist in *locals*. find-free-vars-expr detects the
           ;; __LABELFN_ entry when a labels function appears in function position.
           (new-locals (compile-labels-build-new-locals new-local-fns))
           (*cstate* (cstate-with *cstate*
                       +cs-local-functions+ (append new-local-fns
                                                    (cstate-local-functions))
                       +cs-locals+ (append new-locals (cstate-locals))
                       +cs-boxed-vars+ (append (mapcar #'car new-locals)
                                               (cstate-boxed-vars))))
           (store-instrs '()))
      (when (and (not (eq fn-defs *labels-once-inner*))
                 (every (lambda (e) (symbolp (first e))) fn-compile-list)
                 (%labels-group-closed-p fn-compile-list))
        (let ((vec (gen-local "LABELSONCE")))
          (return-from compile-labels-boxed
            `(,@box-instrs
              (:declare-local ,vec "LispObject")
              (:once ,@(let ((*cstate* outer-cstate)
                             (*labels-once-inner* fn-defs))
                         (compile-expr
                          `(function
                            (lambda ()
                             (labels ,fn-defs
                               ,@(loop for f in body
                                       while (and (consp f) (eq (car f) 'declare))
                                       collect f)
                               (vector ,@(mapcar (lambda (e) `(function ,(first e)))
                                                 fn-compile-list)))))))
                     (:castclass "LispFunction")
                     (:callvirt "LispFunction.Invoke0"))
              (:stloc ,vec)
              ,@(loop for e in fn-compile-list
                      for i from 0
                      append `((:ldloc ,(fourth e)) (:ldc-i4 0)
                               (:ldloc ,vec) ,@(compile-expr i) (:call "Runtime.Aref")
                               (:stelem-ref)))
              ,@(compile-progn body)))))
      ;; Compile each function and store into its box.
      ;; CL spec: labels creates an implicit block named after the function.
      ;; ((setf sym) names: block sym).
      ;; Pass name-str + set *tco-local-fn-key* so compile-lambda enables self-TCO.
      (dolist (entry fn-compile-list)
        (let* ((name (first entry))
               (params (second entry))
               (fn-body (third entry))
               (key (fourth entry))
               (name-str (mangle-name name))
               (typed-specs (and (symbolp name)
                                 (%local-typed-specs name params fn-body body)))
               ;; Rebind *tco-self-symbol* to THIS labels function's symbol:
               ;; the self-call identity check must match g, not a stale
               ;; enclosing defun (whose symbol would make a tail call to
               ;; that outer defun falsely TCO-branch to g's loop).
               (compile-thunk
                 (lambda ()
                   (let ((*cstate* (cstate-with *cstate*
                                     +cs-tco-local-fn-key+ key
                                     +cs-tco-self-symbol+ (if (symbolp name) name nil))))
                     (compile-lambda params
                                     (if (fifth entry)
                                         (%pfn-wrap-body name fn-body (car (fifth entry)))
                                         (%local-fn-block-body name fn-body))
                                     name-str))))
               ;; Speculative direct+TCO: try compiling this labels fn
               ;; through the direct path so a single self-tail-recursion is
               ;; TCO'd instead of overflowing. Accept only when the generated
               ;; body is provably self-contained; otherwise recompile via the
               ;; unchanged closure path. Symbol-named fns only (the box key is
               ;; matched by name in compile-lambda / -function-body-direct).
               (typed-instrs
                 (and typed-specs
                      (let ((*cstate* (cstate-with *cstate*
                                        +cs-labels-direct-speculation+
                                        (cons name-str key)))
                            (*local-typed-entry-request*
                              (list name-str name key typed-specs :labels)))
                        (funcall compile-thunk))))
               (lambda-instrs
                 (cond
                   ((and typed-instrs
                         (labels-direct-speculation-acceptable-p typed-instrs key))
                    typed-instrs)
                   ((not (symbolp name)) (funcall compile-thunk))
                   (t (let ((spec-instrs
                              (let ((*cstate* (cstate-with *cstate*
                                                +cs-labels-direct-speculation+
                                                (cons name-str key))))
                                (funcall compile-thunk))))
                        (if (labels-direct-speculation-acceptable-p spec-instrs key)
                            spec-instrs
                            (funcall compile-thunk)))))))
          (setf store-instrs
                (append store-instrs
                        `((:ldloc ,key) (:ldc-i4 0)
                          ,@lambda-instrs
                          (:stelem-ref))))))
      ;; Compile body
      `(,@box-instrs
        ,@store-instrs
        ,@(compile-progn body)))))

(defun compile-labels-build-new-locals (new-local-fns)
  "Shared helper: build the *locals* additions for a labels group (box-as-variable bindings)."
  (mapcar (lambda (lf) (cons (%labelfn-local-sym (first lf)) (second lf)))
          new-local-fns))

(defun %labels-mutual-long-positions (fn-defs arity)
  "For each of the ARITY parameter positions of a mutual-TCO labels group, true
   when every function declares its parameter there FIXNUM, never captures it
   in a closure, and does not bind it special: the position's shared slot is
   then a raw Int64. One function without the declaration, or with a parameter
   of that position boxed, captured or special, keeps the position a LispObject."
  (let ((ok (make-list arity :initial-element t)))
    (dolist (fdef fn-defs)
      (let* ((params (cadr fdef))
             (body (cddr fdef))
             (fx (extract-fixnum-locals body))
             (info (multiple-value-list (params-needs-boxing body params)))
             (boxing (first info))
             (captured (second info))
             (specials (%union-eq (fn-body-special-params body params)
                                  (remove-if-not #'global-special-p params))))
        (setf ok (loop for p in params
                       for o in ok
                       collect (and o
                                    (member (var-name p) fx :test #'string=)
                                    (not (member (var-name p) boxing :test #'string=))
                                    (not (member (var-name p) captured :test #'string=))
                                    (not (member p specials)))))))
    (mapcar (lambda (x) (and x t)) ok)))

(defun compile-labels-mutual-tco (fn-defs body arity)
  "Compile (labels ...) where all functions have the same required ARITY.
   Emits closures in boxes for non-tail calls, plus a dispatch loop for
   mutual tail call optimization.
   Dispatch loop structure:
     TCOLOOP: dispatch by WHICH_FN index -> fn body sections
     Each fn body section: tail calls to siblings -> br TCOLOOP; normal return -> br TCOEND.
   The labels body is compiled with *labels-mutual-tco* active so its own
   tail calls to labels fns also enter the dispatch loop directly."
  ;; Phase 1: allocate boxes (for non-tail calls), same as compile-labels-boxed
  (let ((box-instrs '())
        (new-local-fns '())
        (fn-compile-list '()))
    (dolist (fdef fn-defs)
      (let* ((name (car fdef))
             (name-str (mangle-name name))
             (key (gen-local name-str)))
        (setf box-instrs
              (append box-instrs
                      `((:declare-local ,key "LispObject[]")
                        (:ldc-i4 1) (:newarr "LispObject")
                        (:stloc ,key))))
        (push (list name-str key t nil nil nil name) new-local-fns)
        (push (list name (cadr fdef) (cddr fdef) key) fn-compile-list)))
    (setf new-local-fns (nreverse new-local-fns))
    (setf fn-compile-list (nreverse fn-compile-list))
    ;; Phase 2: compile closures into boxes; *labels-mutual-tco* is NIL here
    ;; (compile-function-body-* resets it) so closures don't emit br-to-outer-TCOLOOP
    (let* ((new-locals (compile-labels-build-new-locals new-local-fns))
           (*cstate* (cstate-with *cstate*
                       +cs-local-functions+ (append new-local-fns
                                                    (cstate-local-functions))
                       +cs-locals+ (append new-locals (cstate-locals))
                       +cs-boxed-vars+ (append (mapcar #'car new-locals)
                                               (cstate-boxed-vars))))
           (store-instrs '()))
      (dolist (entry fn-compile-list)
        (let ((name (first entry))
              (params (second entry))
              (fn-body (third entry))
              (key (fourth entry)))
          (let* ((name-str (mangle-name name))
                 ;; Rebind *tco-self-symbol* per labels function (see
                 ;; compile-labels-boxed): a stale enclosing defun symbol
                 ;; falsely matches tail calls to that outer defun.
                 (lambda-instrs (let ((*cstate* (cstate-with *cstate*
                                                  +cs-tco-local-fn-key+ key
                                                  +cs-tco-self-symbol+
                                                  (if (symbolp name) name nil))))
                                  (compile-lambda params (%local-fn-block-body name fn-body)
                                                  name-str))))
            (setf store-instrs
                  (append store-instrs
                          `((:ldloc ,key) (:ldc-i4 0)
                            ,@lambda-instrs
                            (:stelem-ref)))))))
      ;; Phase 3: dispatch loop infrastructure
      ;; shared-param-keys: one LispObject local per param position, shared across all fn bodies
      ;; which-fn-key: System.Int32 local that selects which fn to dispatch to
      (let* ((shared-param-keys
               (loop for i from 0 below arity
                     collect (gen-local (format nil "LMARG~D" i))))
             (long-flags (%labels-mutual-long-positions fn-defs arity))
             (long-keys (loop for k in shared-param-keys
                              for f in long-flags
                              when f collect k))
             (which-fn-key (gen-local "LMWFN"))
             (tcoloop-label (gen-label "LMTCO"))
             (tcoend-label (gen-label "LMEND"))
             ;; mtco-table: (name-str fn-index which-fn-key tcoloop-label shared-param-keys)
             (mtco-table
               (loop for fdef in fn-defs
                     for i from 0
                     collect (list (mangle-name (car fdef))
                                   i
                                   which-fn-key
                                   tcoloop-label
                                   shared-param-keys)))
             ;; Int32 type string recognized by CilAssembler
             (int32-type "Int32")
             ;; Per-fn CIL labels for dispatch targets
             (fn-labels
               (loop for i from 0 below (length fn-defs)
                     collect (gen-label (format nil "LMF~D" i)))))
        ;; Phase 4: compile labels body with *labels-mutual-tco* active
        ;; Tail calls to labels fns emit: store args, set which-fn, br tcoloop-label
        (let* ((*cstate* (cstate-with *cstate* +cs-labels-mutual-tco+
                                      (append mtco-table (cstate-labels-mutual-tco))
                                      +cs-long-locals+
                                      (append long-keys (cstate-long-locals))))
               (body-instrs (compile-progn body)))
          ;; Phase 5: dispatch instructions (beq for fns 0..N-2; fn N-1 falls through)
          (let ((dispatch-instrs
                  (loop for lbl in (butlast fn-labels)
                        for i from 0
                        append `((:ldloc ,which-fn-key)
                                 (:ldc-i4 ,i)
                                 (:beq ,lbl)))))
            ;; Phase 6: compile fn body sections inline (no compile-lambda wrapper)
            ;; Each section: fn's params bound to shared-param-keys, *labels-mutual-tco* active
            ;; Sections emitted in order: fn[N-1] (fall-through target), fn[0], ..., fn[N-2]
            (let* ((fn-body-sections
                     (loop for fdef in fn-defs
                           for lbl in fn-labels
                           collect
                           (let* ((params (cadr fdef))
                                  (fn-body (cddr fdef))
                                  ;; The section binds each param to a plain shared
                                  ;; LispObject local. An outer variable of the SAME
                                  ;; name may be boxed or numerically typed; those
                                  ;; per-name context lists must be shadowed here or
                                  ;; a param reference compiles as a box-deref /
                                  ;; native unbox of a raw value.
                                  (param-names (mapcar #'var-name params))
                                  (shadowed-p (lambda (x)
                                                (member (if (symbolp x) (var-name x) x)
                                                        param-names :test #'string=)))
                                  (shadowed-key-p (lambda (e)
                                                    (member (if (consp e) (car e) e)
                                                            param-names :test #'string=)))
                                  (fn-instrs
                                    (let ((*fixnum-locals* (remove-if shadowed-key-p *fixnum-locals*))
                                          ;; *small-int-locals* is slot-keyed;
                                          ;; a param shadowing the name owns a
                                          ;; different slot (SMALL-INT-LOCAL-RANGE).

                                          (*double-float-locals* (remove-if shadowed-key-p *double-float-locals*))
                                          (*single-float-locals* (remove-if shadowed-key-p *single-float-locals*))
                                          (*decimal-locals* (remove-if shadowed-key-p *decimal-locals*))
                                          ;; *long-locals* is slot-keyed, so a
                                          ;; param shadowing the name is not a
                                          ;; match to begin with (NATIVE-SLOT-P).

                                          ;; One pack update: params into locals,
                                          ;; boxed/numeric-array shadowing, reset of
                                          ;; outer self-TCO (dispatch bodies have
                                          ;; their own context), and the active
                                          ;; mutual-TCO table.
                                          (*cstate* (cstate-with *cstate*
                                                      +cs-locals+
                                                      (append (loop for p in params
                                                                    for key in shared-param-keys
                                                                    collect (cons p key))
                                                              (cstate-locals))
                                                      +cs-boxed-vars+
                                                      (remove-if shadowed-p (cstate-boxed-vars))
                                                      +cs-numeric-array-locals+
                                                      (remove-if shadowed-key-p (cstate-numeric-array-locals))
                                                      +cs-tco-self-name+ nil
                                                      +cs-tco-self-symbol+ nil
                                                      +cs-tco-loop-label+ nil
                                                      +cs-tco-param-entries+ nil
                                                      +cs-self-fn-local+ nil
                                                      +cs-tco-local-fn-key+ nil
                                                      +cs-labels-mutual-tco+
                                                      (append mtco-table (cstate-labels-mutual-tco))
                                                      +cs-long-locals+
                                                      (append long-keys (cstate-long-locals))))
                                          ;; Dispatch body is always in tail position;
                                          ;; its result IS the result of the labels form
                                          (*in-tail-position* t)
                                          ;; ... not of the enclosing body: its tail
                                          ;; VALUES is no answer to that body's caller.
                                          (*mv-mode-local* nil))
                                      (compile-progn (%local-fn-block-body (car fdef) fn-body)))))
                             (cons lbl fn-instrs))))
                   ;; Emit order: fn[N-1] first (fall-through from dispatch), then fn[0]..fn[N-2]
                   (sections-in-emit-order
                     (append (last fn-body-sections) (butlast fn-body-sections)))
                   ;; All section code: label + body + br to TCOEND
                   (all-section-code
                     (loop for (lbl . body-code) in sections-in-emit-order
                           append `((:label ,lbl)
                                    ,@body-code
                                    (:br ,tcoend-label)))))
              ;; Assemble complete instruction list
              `(,@(loop for key in shared-param-keys
                        collect `(:declare-local ,key ,(if (member key long-keys) "Int64" "LispObject")))
                (:declare-local ,which-fn-key ,int32-type)
                ,@box-instrs
                ,@store-instrs
                ,@body-instrs
                (:br ,tcoend-label)
                (:label ,tcoloop-label)
                ,@dispatch-instrs
                ,@all-section-code
                (:label ,tcoend-label)))))))))

(defun %lifted-sibling-local-functions (sibs local-keys)
  "The *LOCAL-FUNCTIONS* entries a capture-lifted body gets for the lifted siblings SIBS (see *LIFTED-SIBLINGS*) it
   calls. The function cell and each variable the sibling takes are parameters of this body, so each entry points
   at the parameter's own slot; a call then passes those slots on."
  (loop for (cell . e) in sibs
        for cell-key = (cdr (assoc cell local-keys))
        for caps = (loop for c in (fourth e)
                         for k = (cdr (assoc (car c) local-keys))
                         collect (and k (cons (car c) k)))
        when (and cell-key (every #'identity caps))
          do (incf *lifted-sibling-count*)
          and collect (list (first e) cell-key nil caps (fifth e) nil (seventh e) nil)))
