;;; cil-forms-let.lisp: let / let*, binding type inference, return type inference
;;; Part of the CIL compiler (A2 instruction list architecture)

(in-package :dotcl.cil-compiler)

;;; ============================================================
;;; let / let*
;;; ============================================================

(defun extract-specials (body)
  "Extract (declare (special ...)) from the beginning of body.
   Strips ALL declarations (ignore, type, etc.) from remaining-body.
   Returns (values specials-list remaining-body)."
  (let ((specials '())
        (rest-body body))
    (loop while (and rest-body
                     (consp (car rest-body))
                     (eq (caar rest-body) 'declare))
          do (dolist (decl (cdar rest-body))
               (when (and (consp decl) (eq (car decl) 'special))
                 (dolist (s (cdr decl))
                   (push s specials))))
             (pop rest-body))
    (values specials rest-body)))

(defun extract-fixnum-locals (body)
  "Scan (declare ...) forms at the head of BODY for fixnum type hints
   on locals. Recognizes:
     (declare (fixnum x y z))
     (declare (type fixnum x y))
   NOTE: `(type (integer LO HI) x)` is NOT treated as fixnum even when
   bounds fit; multiplication on such a var could produce a result outside
   fixnum range that we'd silently wrap (CL mandates bignum promotion).
   Users who want the optimization must declare `fixnum` explicitly.
   Returns a list of symbol-names (strings) declared fixnum."
  (let ((result '()))
    (dolist (form body)
      (unless (and (consp form) (eq (car form) 'declare))
        (return))
      (dolist (decl (cdr form))
        (when (consp decl)
          (cond
            ;; (fixnum x y ...)
            ((eq (car decl) 'fixnum)
             (dolist (v (cdr decl))
               (when (symbolp v) (pushnew (var-name v) result :test #'string=))))
            ;; (type fixnum x y ...)
            ((and (eq (car decl) 'type) (eq (cadr decl) 'fixnum))
             (dolist (v (cddr decl))
               (when (symbolp v) (pushnew (var-name v) result :test #'string=))))))))
    result))

(defun %character-alias-p (name)
  "True when NAME is a DEFTYPE that expands, through other DEFTYPEs, to CHARACTER ((deftype rune () (quote character)),
   as closure-common and cxml have it): a variable declared with it is a character as much as one declared CHARACTER."
  (and name (symbolp name) (not (eq name (quote character)))
       *known-type-name-p-fn* *typexpand-1-fn*
       (eq (funcall *known-type-name-p-fn* name) :deftype)
       (null (find-class name nil))
       (let ((ty name))
         (dotimes (i 8 nil)
           (multiple-value-bind (e expanded)
               (handler-case (funcall *typexpand-1-fn* ty) (error () (values nil nil)))
             (unless (and expanded (not (eq e ty))) (return nil))
             (when (eq e (quote character)) (return t))
             (unless (and (symbolp e) e) (return nil))
             (setq ty e))))))

(defun extract-character-locals (body)
  "Scan (declare ...) forms at the head of BODY for CHARACTER type hints on
   locals, in both spellings: (declare (character c)) and
   (declare (type character c)). Returns a list of symbol-name strings.

   The CHAR= family is the only reader; see *CHARACTER-LOCALS*."
  (let ((result '()))
    (dolist (form body)
      (unless (and (consp form) (eq (car form) 'declare))
        (return))
      (dolist (decl (cdr form))
        (when (consp decl)
          (cond
            ((eq (car decl) 'character)
             (dolist (v (cdr decl))
               (when (symbolp v) (pushnew (var-name v) result :test #'string=))))
            ((and (eq (car decl) 'type) (eq (cadr decl) 'character))
             (dolist (v (cddr decl))
               (when (symbolp v) (pushnew (var-name v) result :test #'string=))))
            ;; The DEFTYPE alias of CHARACTER, in both spellings: (type rune c) and (rune c).
            ((and (eq (car decl) (quote type)) (%character-alias-p (cadr decl)))
             (dolist (v (cddr decl))
               (when (symbolp v) (pushnew (var-name v) result :test (function string=)))))
            ((and (symbolp (car decl)) (%character-alias-p (car decl)))
             (dolist (v (cdr decl))
               (when (symbolp v) (pushnew (var-name v) result :test (function string=)))))))))
    result))

(defun extract-u64-locals (body)
  "Scan the head (declare ...) forms of BODY for locals declared an integer type
   whose values need the 64th bit and fit in it ((unsigned-byte 64), (mod
   2^64), (integer 0 HI) with HI past int64). Returns a list of symbol-name
   strings. Such a local can hold its value's bits in an Int64 slot."
  (let ((result '()))
    (dolist (form body)
      (unless (and (consp form) (eq (car form) 'declare))
        (return))
      (dolist (decl (cdr form))
        (when (consp decl)
          (multiple-value-bind (type vars)
              (if (eq (car decl) 'type)
                  (values (cadr decl) (cddr decl))
                  (values (car decl) (cdr decl)))
            (let ((range (declared-integer-range type)))
              (when (and range
                         (>= (car range) 0)
                         (<= (cdr range) #xFFFFFFFFFFFFFFFF)
                         (> (cdr range) +int64-max+))
                (dolist (v vars)
                  (when (symbolp v)
                    (pushnew (var-name v) result :test #'string=)))))))))
    result))

(defun extract-small-int-locals (body)
  "Scan head (declare ...) forms for bounded integer type hints,
   (signed-byte N) / (unsigned-byte N) / bit / (integer LO HI), on locals.
   Returns an alist (name-string . (LO . HI)) for those whose range fits int64.
   Unlike extract-fixnum-locals these carry a TIGHT range, so expr-int-range can
   prove a product stays in int64 (native) or, when it can't, fall back to the
   promoting path (bignum). This is the CL-compliant generalization of the case
   extract-fixnum-locals deliberately punted on before the range gate."
  (let ((result '()))
    (dolist (form body)
      (unless (and (consp form) (eq (car form) 'declare))
        (return))
      (dolist (decl (cdr form))
        (when (consp decl)
          (multiple-value-bind (type vars)
              (if (eq (car decl) 'type)
                  (values (cadr decl) (cddr decl))
                  (values (car decl) (cdr decl)))
            (let ((range (declared-integer-range type)))
              (when (and range (range-fits-int64-p range))
                (dolist (v vars)
                  (when (symbolp v)
                    (pushnew (cons (var-name v) range) result
                             :key #'car :test #'string=)))))))))
    result))

(defparameter +native-int-ops+
  '(+ - * 1+ 1- logand logior logxor lognot ash logbitp
    zerop plusp minusp evenp oddp = /= < > <= >= min max
    mod rem floor truncate
    ldb dpb mask-field deposit-field
    logandc1 logandc2 logorc1 logorc2 lognand lognor logeqv
    aref svref elt char schar the)
  "Operators whose compiler support reads an integer argument as a raw int64
   (compile-as-long), so a reference in argument position costs no unbox when
   the variable's slot is already native.")

(defun %inline-int-param-use-p (form var)
  "True when FORM calls a recorded INLINE function, as (F ARGS...) or
   (FUNCALL (FUNCTION F) ARGS...), and passes VAR itself as an argument whose
   parameter the definition declares FIXNUM or a bounded integer type. Only for
   an all-required lambda list of the same length, the one shape
   MAYBE-EXPAND-INLINE substitutes; anything else answers NIL."
  (multiple-value-bind (name args)
      (cond ((and (consp form) (eq (car form) 'funcall)
                  (consp (cdr form)) (consp (cadr form))
                  (eq (car (cadr form)) 'function)
                  (consp (cdr (cadr form))))
             (values (cadr (cadr form)) (cddr form)))
            ((and (consp form) (symbolp (car form)) (car form))
             (values (car form) (cdr form)))
            (t (values nil nil)))
    (let ((def (and name
                    (or (symbolp name) (%setf-function-name-p name))
                    (consp args)
                    (null (cdr (last args)))
                    (member var args :test #'eq)
                    (gethash name *inline-defs*))))
      (when def
        (let ((params (car def)) (body (cdr def)))
          (when (and (listp params)
                     (every #'symbolp params)
                     (notany (lambda (p) (member p lambda-list-keywords)) params)
                     (= (length params) (length args)))
            (let ((int-names (append (extract-fixnum-locals body)
                                     (mapcar #'car (extract-small-int-locals body)))))
              (loop for p in params
                    for a in args
                    thereis (and (eq a var)
                                 (member (var-name p) int-names
                                         :test #'string=))))))))))

(defun %native-int-use-p (var body)
  "True when BODY syntactically reads VAR as an argument of a +NATIVE-INT-OPS+
   form. Gates the range-proven Int64 slot promotion in COMPILE-LET: a raw slot
   pays for itself only when some read skips an unbox, and a variable used purely
   in generic positions would just gain a Fixnum.Make on every read.

   Deliberately syntactic and under-approximating; BODY is unexpanded source
   here, so a use that only appears after macroexpansion is not seen and the
   binding simply stays boxed. Over-approximating in the other direction is
   harmless too: a wrong guess costs performance, never correctness, since both
   representations of the slot are fully compiled for.

   A call of a recorded INLINE function counts too, (F ... VAR ...) or
   (FUNCALL #'F ... VAR ...) with F a symbol or (SETF G), when the parameter
   VAR is passed as is declared an integer type: the substituted body binds that
   parameter to a raw slot, so VAR is read without an unbox. This is what the
   SETF expansion of an INLINE setf function looks like: its place arguments are
   bound to temps that are only passed on (see %INLINE-INT-PARAM-USE-P)."
  (labels ((arg-p (args)
             (do ((a args (cdr a)))
                 ((not (consp a)) nil)
               (when (eq (car a) var) (return t))))
           (walk (form)
             (and (consp form)
                  (let ((head (car form)))
                    (cond
                      ((eq head 'quote) nil)
                      ((and (symbolp head)
                            (member head +native-int-ops+ :test #'eq)
                            (arg-p (cdr form)))
                       t)
                      ((%inline-int-param-use-p form var) t)
                      ;; The value stored into an element of an integer array of a known kind: the store
                      ;; takes it raw ((setf (aref a i) v), or %AREF-SET).
                      ((and (consp (cdr form)) (listp (cddr form)) (cddr form)
                            (listp (cdr (last form)))
                            (eq (car (last form)) var)
                            (or (and (eq head 'setf) (= (length form) 3) (consp (cadr form))
                                     (eq (car (cadr form)) 'aref)
                                     (numeric-array-aref-info (cadr form)))
                                (and (eq head '%aref-set) (>= (length form) 4) (symbolp (cadr form))
                                     (numeric-array-aref-info `(aref ,(cadr form) ,@(butlast (cddr form)))))))
                       t)
                      ;; Stored into a variable whose slot is a raw integer.
                      ((and (member head '(setq setf))
                            ;; BODY is unexpanded source: a SETF can have a backquote
                            ;; COMMA structure as its tail ((setf place . ,args)), so
                            ;; walk the pairs only while they are conses.
                            (do ((a (cdr form) (cddr a)))
                                ((not (and (consp a) (consp (cdr a)))) nil)
                              (let ((v (car a)) (val (cadr a)))
                                (when (and (eq val var) (symbolp v) v
                                           (or (native-slot-p v (cstate-long-locals))
                                               (u64-native-local-p v)))
                                  (return t)))))
                       t)
                      ;; The init of another binding, which may get a raw slot
                      ;; in turn.
                      ((and (member head '(let let*)) (consp (cdr form)) (listp (cadr form))
                            (some (lambda (b)
                                    (and (consp b) (consp (cdr b))
                                         (eq (strip-value-wrappers (cadr b)) var)))
                                  (cadr form)))
                       t)
                      ;; A call of a global macro with VAR as a direct argument, read through its expansion
                      ;; ((%and a mask) of a fixnum-macro library).
                      ((and (arg-p (cdr form))
                            (let ((exp (%avt-macro-expansion-for-uses form)))
                              (and exp (walk exp))))
                       t)
                      (t (do ((r form (cdr r)))
                             ((not (consp r)) nil)
                           (when (walk (car r)) (return t)))))))))
    (do ((r body (cdr r)))
        ((not (consp r)) nil)
      (when (walk (car r)) (return t)))))

(defparameter +native-float-ops+
  '(+ - * / 1+ 1- = /= < > <= >= min max abs zerop plusp minusp the
    floor truncate ceiling round ffloor ftruncate fceiling fround
    sqrt log sin cos tan atan sinh cosh tanh exp))

(defun %inline-single-param-use-p (form var)
  "True when FORM calls an INLINE local function passing VAR for a parameter
   declared SINGLE-FLOAT."
  (let* ((head (car form))
         (plan (and (symbolp head) head (nth 5 (local-function-entry head)))))
    (and plan
         (loop for p in (second plan)
               for a in (cdr form)
               thereis (and (eq a var) (%single-declared-p p (third plan)))))))

(defun %native-float-use-p (var forms)
  "True when FORMS read VAR as an argument of a +NATIVE-FLOAT-OPS+ form, or
   pass it to an INLINE local function's SINGLE-FLOAT parameter."
  (labels ((walk (form)
             (and (consp form)
                  (let ((head (car form)))
                    (cond
                      ((eq head 'quote) nil)
                      ((and (member head +native-float-ops+ :test #'eq)
                            (do ((a (cdr form) (cdr a)))
                                ((not (consp a)) nil)
                              (when (eq (strip-value-wrappers (car a)) var) (return t))))
                       t)
                      ;; The place of an INCF / DECF: the sum is computed in float.
                      ((and (member head '(incf decf)) (consp (cdr form))
                            (eq (strip-value-wrappers (cadr form)) var))
                       t)
                      ;; The init of another binding, which may be inferred a
                      ;; float in turn.
                      ((and (member head '(let let*)) (consp (cdr form)) (listp (cadr form))
                            (some (lambda (b)
                                    (and (consp b) (consp (cdr b))
                                         (eq (strip-value-wrappers (cadr b)) var)))
                                  (cadr form)))
                       t)
                      ((%inline-single-param-use-p form var) t)
                      ;; The value stored into an element of a proven float array ((setf (aref a i)
                      ;; v), or %AREF-SET, which INCF / DECF of an element can expand to):
                      ;; the store takes it raw. Into an array of unknown type it would only
                      ;; add a box, so the array has to be known.
                      ((and (eq head '%aref-set) (consp (cdr form)) (consp (cddr form))
                            (consp (cdddr form)) (listp (cdr (last form)))
                            (eq (strip-value-wrappers (car (last form))) var)
                            (symbolp (cadr form))
                            (numeric-array-aref-float-kind
                             `(aref ,(cadr form) ,@(butlast (cddr form)))))
                       t)
                      ;; (also one pair of several: (setf (aref a i) x (aref a j) v) is a swap)
                      ((and (eq head 'setf) (consp (cdr form))
                            (do ((a (cdr form) (cddr a)))
                                ((not (and (consp a) (consp (cdr a)))) nil)
                              (when (and (consp (car a)) (eq (car (car a)) 'aref)
                                         (eq (strip-value-wrappers (cadr a)) var)
                                         (numeric-array-aref-float-kind (car a)))
                                (return t))))
                       t)
                      ;; The value assigned to a variable declared DOUBLE-FLOAT.
                      ((and (member head '(setq psetq setf psetf)) (listp (cdr form))
                            (do ((a (cdr form) (cddr a)))
                                ((not (and (consp a) (consp (cdr a)))) nil)
                              (when (and (symbolp (car a))
                                         (eq (strip-value-wrappers (cadr a)) var)
                                         (or (member (var-name (car a)) *double-float-locals*
                                                     :test #'string=)
                                             ;; a variable the compiler has already made a
                                             ;; native double (an inferred one)
                                             (and (boundp '*cstate*)
                                                  (native-slot-p (car a)
                                                                 (cstate-native-double-locals)))))
                                (return t))))
                       t)
                      ;; An arm of an IF, whose other arm may make it a float.
                      ((and (eq head 'if) (consp (cdr form)) (consp (cddr form))
                            (or (eq (strip-value-wrappers (caddr form)) var)
                                (and (consp (cdddr form))
                                     (eq (strip-value-wrappers (cadddr form)) var))))
                       t)
                      ;; An argument a global function's FTYPE declares a DOUBLE-FLOAT (its
                      ;; typed entry takes it raw).
                      ((and (symbolp head) head
                            (not (local-function-entry head))
                            (let ((types (gethash head *function-arg-types*)))
                              (and (listp types)
                                   (do ((a (cdr form) (cdr a))
                                        (ty types (cdr ty)))
                                       ((or (not (consp a)) (not (consp ty))
                                            (member (car ty) lambda-list-keywords))
                                        nil)
                                     (when (and (eq (strip-value-wrappers (car a)) var)
                                                (%double-float-type-spec-p (car ty)))
                                       (return t))))))
                       t)
                      ;; The value checked against a float slot type, or stored
                      ;; into a structure with raw slots (an inlined constructor).
                      ((and (eq head '%check-slot-type) (consp (cdr form))
                            (eq (strip-value-wrappers (cadr form)) var)
                            (consp (cddr form)) (consp (caddr form))
                            (eq (car (caddr form)) 'quote)
                            (member (cadr (caddr form))
                                    '(double-float single-float long-float short-float)))
                       t)
                      ;; An argument of a call that is substituted inline: it
                      ;; is the init of the parameter's binding there.
                      ((and (symbolp head) head
                            (gethash head *inline-defs*)
                            (do ((a (cdr form) (cdr a)))
                                ((not (consp a)) nil)
                              (when (eq (strip-value-wrappers (car a)) var) (return t)))
                            (maybe-expand-inline head form))
                       t)
                      ((and (eq head '%make-struct) (consp (cdr form))
                            (consp (cadr form)) (eq (car (cadr form)) 'quote)
                            (gethash (cadr (cadr form)) *struct-raw-layouts*)
                            (do ((a (cddr form) (cdr a)))
                                ((not (consp a)) nil)
                              (when (eq (strip-value-wrappers (car a)) var) (return t))))
                       t)
                      (t (do ((r form (cdr r)))
                             ((not (consp r)) nil)
                           (when (walk (car r)) (return t)))))))))
    (some #'walk forms)))

(defun/pass infer-small-int-bindings "infer:small-int" (binding-info needs-boxing mutated)
  "For plain lexical (non-special, non-boxed, non-mutated) let bindings whose
   init has a statically provable int64 range (expr-int-range), return an alist
   (SLOT-KEY . (LO . HI)) to extend *small-int-locals* for the body. This is
   what makes an undeclared let var like crc's new-rmdr = (logior bit (* rmdr 2))
   participate in native int64 arithmetic. Mutated bindings are excluded: a setf
   could move the value outside the init range, breaking the range gate's
   soundness (and the inline unbox-fixnum, which assumes a Fixnum). The ranges
   are the ones %LET-INT-RANGE-INITS computed in the scope the inits are
   evaluated in: in the body an init (X X) would ask about the new X."
  (loop for b in binding-info
        for e = (assoc (fourth b) *let-int-range-inits* :test #'equal)
        when (and e
                  (not (third b))
                  (not (member (var-name (first b)) needs-boxing :test #'string=))
                  (not (member (var-name (first b)) mutated :test #'string=)))
          collect e))

;;; ------------------------------------------------------------
;;; A LET variable bound to the sum of two int64 values, read only by comparisons
;;; and by assignments to a FIXNUM variable
;;; ------------------------------------------------------------
;;;
;;; babel's UTF-8 octet counter is
;;;   (let ((new (+ (cond ((< code #x80) 1) ... (t 4)) noctets)))
;;;     (if (and (plusp max) (> new max)) (loop-finish) (setq noctets new)))
;;; with NOCTETS a fixnum. The range of the sum leaves int64 by a few units, so
;;; EXPR-INT-RANGE has nothing to say about NEW, which stays a boxed integer
;;; (a Fixnum made per character past the small-integer cache) and is unboxed
;;; again by the SETQ. When every use of NEW is a comparison or the value of a
;;; SETQ of a fixnum-declared variable (which signals for a bignum anyway), and at
;;; least one use is such a SETQ, NEW may be declared FIXNUM: an int64 slot, and the
;;; sum is checked for overflow where it is bound (COMPILE-EXPR-TO-LONG, as for any
;;; fixnum-declared binding). The only difference is where a sum past the fixnum
;;; range is reported: at the binding instead of at the SETQ (a comparison made in
;;; between would have used the bignum). A variable that is only compared is left
;;; alone: for a sum past the range the comparison answers, it does not signal.

(defparameter +sum-var-compare-ops+ '(< > <= >= = /=))

(defun %sum-var-uses-ok-p (var form bound-names)
  "True when every mention of the symbol VAR in FORM is an argument of a numeric
   comparison, or the value of a (SETQ target VAR) whose target is a fixnum-typed
   local that is not named in BOUND-NAMES (names this LET binds), and at least one
   mention is such a SETQ value: only then does a sum past the fixnum range fail in
   the original too (at the SETQ); a variable that is only compared would have
   compared the bignum. Anything else (an argument of another operator, a returned
   value, a declaration, a closure capture, quoted data excepted) is a use that
   wants the value itself."
  (let ((assigned nil))
  (labels ((ok (f)
             (cond ((eq f var) nil)
                   ((atom f) t)
                   ((eq (car f) 'quote) t)
                   ((member (car f) +sum-var-compare-ops+)
                    (and (listp (cdr f)) (null (cdr (last f)))
                         (every (lambda (a) (or (eq a var) (ok a))) (cdr f))))
                   ((member (car f) '(setq))
                    (and (listp (cdr f)) (null (cdr (last f)))
                         (evenp (length (cdr f)))
                         (loop for (target val) on (cdr f) by #'cddr
                               always (and (not (eq target var))
                                           (if (eq val var)
                                               (and (symbolp target)
                                                    (not (member (var-name target) bound-names
                                                                 :test #'string=))
                                                    (fixnum-typed-p target)
                                                    (setq assigned t))
                                               (ok val))))))
                   (t (loop for tail = f then (cdr tail)
                            while (consp tail)
                            always (ok (car tail))
                            finally (return (or (null tail) (ok tail))))))))
    (and (ok form) assigned))))

(defun %sum-var-fixnum-declarations (binding-info sequential-p body real-body
                                     mutated captured needs-boxing)
  "The names of the parallel LET's bindings to declare FIXNUM (see above), or NIL."
  (unless sequential-p
    (let ((bound (mapcar (lambda (b) (var-name (first b))) binding-info)))
      (loop for b in binding-info
            for v = (first b)
            for init = (second b)
            when (and (not (third b))
                      (symbolp v)
                      (consp init) (eq (car init) '+)
                      (consp (cdr init)) (consp (cddr init)) (null (cdddr init))
                      (not (member (var-name v) mutated :test #'string=))
                      (not (member (var-name v) captured :test #'string=))
                      (not (member (var-name v) needs-boxing :test #'string=))
                      (not (%avt-var-declared-p v body))
                      (let ((ra (expr-int-range (second init)))
                            (rb (expr-int-range (third init)))
                            (r (expr-int-range init)))
                        (and ra rb (range-fits-int64-p ra) (range-fits-int64-p rb)
                             (not (and r (range-fits-int64-p r)))))
                      (%sum-var-uses-ok-p v real-body bound))
              collect v))))

;;; ------------------------------------------------------------
;;; The type of an assigned LET variable: its init and every assignment
;;; ------------------------------------------------------------
;;;
;;; INFER-SMALL-INT-BINDINGS and the induction declarations type a binding from
;;; its init alone, so a variable the body assigns stays a LispObject: the
;;; registers of a hash (A = (MOD32+ A ...)) are boxed at every assignment.
;;; Here the body is walked once, with its macros expanded, collecting each
;;; value assigned to each variable bound in it as a small expression over the
;;; ranges of those variables (an IR). The ranges are then solved together,
;;; starting from nothing and growing each variable's range to cover its
;;; sources until nothing changes; a variable still growing after a few rounds
;;; is given up (a counter has no bound). A variable whose range comes out
;;; finite is declared that type, and the existing declared paths take over
;;; (a raw Int64 slot, or the (UNSIGNED-BYTE 64) bits slot).
;;;
;;; The walk gives up on the whole LET (no declaration) at anything it does not
;;; model: a special form it does not know, an FLET that hides a macro, a body
;;; too large. A form it does not understand otherwise only has an unknown
;;; value. Names are resolved the way the compiler does (VAR-NAME); a reference
;;; that matches a binding by name but not by identity is unknown.
;;;
;;; IR: (:K LO . HI) a known range, (:CELL . C) the range of variable C,
;;; (:OP OP ARG...) arithmetic, (:U A B) either, (:MEET A LO . HI) A within a
;;; known range, :TOP unknown.
;;; A cell is #(SYM DECL SOURCES TOP CUR NATIVE READS PENDING): DECL a declared range
;;; (then the sources do not matter), SOURCES the IR of the init and of every
;;; assigned value, TOP true when some value is unknown, CUR the solved range
;;; or :EMPTY, NATIVE the number of reads where an integer is used raw (an
;;; operand of arithmetic, a subscript, the init of a binding declared an
;;; integer type, which is how an INLINE function's parameter reads it), READS
;;; the number of all reads. Each other read of a raw slot boxes the value
;;; (Fixnum.Make, BoxU64), where a boxed slot boxes once per assignment.
;;; PENDING is (:PENDING . TAGS) for a NIL init the body overwrites before it
;;; can be read (%NIL-INIT-FIRST-ASSIGNMENT), until the walk reaches that
;;; assignment (%AVT-ASSIGNED-VALUE).

(defvar *avt-scope* nil
  "Bindings in scope during the walk, innermost first: (:VAR SYM . CELL),
   (:FN NAME) or (:BLOCK NAME . CELL), the cell collecting the values of the
   RETURN-FROMs to that block.")

(defvar *avt-nonneg* nil
  "(SYM . CELL) of the counters bound in the walk that cannot be negative: see %AVT-NONNEG-COUNTERS.")

(defvar *avt-temps* nil
  "(SYM INIT CELL) of the uninterned variables the walk bound by a parallel LET with an init
   (what PSETQ expands into): a value that is just such a variable is read as its init.")

(defvar *avt-required-reals* nil
  "(SYM . CELL) of the variables the walk bound to (%REQUIRE-REAL ...): real numbers.")

(defvar *avt-trips* nil
  "How many times the form being walked may run per run of the LET the walk started at: a number,
   :INF when a loop the walk does not count may repeat it, NIL when the walk does not count at all.")

(defvar *avt-counted-tagbody* nil
  "(TAGBODY-FORM . TRIPS) of the DOTIMES loop whose body the walk is about to enter.")

(defvar *avt-inits* nil
  "(SYM INIT CELL) of every variable the walk bound with an init form: what %AVT-INNER-FLOAT-VARS reads.")

(defvar *avt-budget* 0
  "Forms the walk may still visit before it gives up.")

(defvar *avt-cells* nil
  "Every cell the walk made.")

(defvar *avt-assignment-hook* nil
  "When non-nil, called with (SYM VALUE) for every SETQ the walk records.")

(defparameter +avt-bound+ (expt 2 130)
  "A range reaching past this is unknown: it keeps the bounds small while a
   counter is still growing.")

(defun %avt-cell (sym sources &optional decl top)
  (let ((c (vector sym decl sources top :empty 0 0 nil)))
    (push c *avt-cells*)
    c))

(defun %avt-k (r) (if (consp r) (list* :k (car r) (cdr r)) :top))

(defvar *avt-go-watch* nil
  "Entries (TAGS . BOX): a GO walked now to one of TAGS sets (CAR BOX).")

(defun %nil-init-first-assignment (var forms &optional tagbody-p)
  "True when the first thing FORMS (a LET body without declarations, or the
   statements of a TAGBODY when TAGBODY-P) do is assign VAR with SETQ or SETF.
   The second value is the tags of the TAGBODYs around that assignment."
  (let ((tags (and tagbody-p (remove-if-not (lambda (f) (or (symbolp f) (integerp f)))
                                            forms))))
    (dolist (f forms nil)
      (cond ((and tagbody-p (atom f)))
            ((atom f) (return nil))
            ((and (or (eq (car f) 'setq)
                      (and (eq (car f) 'setf) (not (macrolet-shadowed-p 'setf))))
                  (consp (cdr f)) (eq (cadr f) var) (consp (cddr f)))
             (return (values t tags)))
            ((member (car f) '(tagbody progn))
             (multiple-value-bind (found inner)
                 (%nil-init-first-assignment var (cdr f) (eq (car f) 'tagbody))
               (return (and found (values t (append inner tags))))))
            (t (return nil))))))

(defun %avt-assigned-value (sym val)
  "The IR of VAL, assigned to SYM. For the assignment that overwrites SYM's
   pending NIL init, the init is live after all when VAL reads SYM or GOes to
   a tag around the assignment: then SYM's values are unknown."
  (let* ((e (%avt-lookup-var sym))
         (c (and e (eq (cadr e) sym) (cddr e)))
         (pending (and c (svref c 7))))
    (if (null pending)
        (%avt-form val)
        (let* ((reads (svref c 6))
               (box (list nil))
               (ir (let ((*avt-go-watch* (cons (cons (cdr pending) box) *avt-go-watch*)))
                     (setf (svref c 7) nil)
                     (%avt-form val))))
          (when (or (car box) (/= reads (svref c 6)))
            (setf (svref c 3) t))
          ir))))

(defun %avt-give-up () (throw '%avt-abort nil))

(defun %avt-integer-type-range (type)
  "The range of the integer TYPE declared or asserted, or NIL."
  (let ((type (%the-value-type type)))
    (if (eq type 'fixnum)
        (cons +int64-min+ +int64-max+)
        (declared-integer-range type))))

(defun %avt-outer-range (form)
  "The range of FORM, which mentions no variable bound inside the walked body,
   from what the compiler knows at the LET: a proven int64 range, or an
   (UNSIGNED-BYTE 64) array element or local. NIL when unknown."
  (or (let ((r (expr-int-range form))) (and r (range-fits-int64-p r) r))
      (let ((f (fold-typed-operand form)))
        (and (or (numeric-array-aref-u64-p f)
                 (and (symbolp f) f (u64-native-local-p f)))
             (cons 0 +u64-mask+)))))

(defun %avt-lookup-var (sym)
  "The innermost scope entry binding a variable named like SYM, or NIL."
  (let ((name (var-name sym)))
    (dolist (e *avt-scope* nil)
      (when (and (eq (car e) :var)
                 (or (eq (cadr e) sym)
                     (string= (var-name (cadr e)) name)))
        (return e)))))

(defun %avt-local-fn-p (name)
  (or (dolist (e *avt-scope* nil)
        (when (and (eq (car e) :fn) (equal (cadr e) name)) (return t)))
      (local-function-entry name)))

(defun %avt-decls (body)
  "(VALUES TYPES SPECIALS) of the leading declarations of BODY: TYPES an alist
   (SYM . RANGE) of the integer types declared, SPECIALS the names declared
   special."
  (let ((types '()) (specials '()))
    (dolist (form body)
      (unless (and (consp form) (eq (car form) 'declare)) (return))
      (dolist (d (cdr form))
        (when (consp d)
          (cond ((eq (car d) 'special)
                 (dolist (v (cdr d)) (push v specials)))
                ((member (car d) '(ignore ignorable dynamic-extent inline notinline
                                   optimize ftype)))
                (t
                 (multiple-value-bind (type vars)
                     (if (eq (car d) 'type)
                         (values (cadr d) (cddr d))
                         (values (car d) (cdr d)))
                   (let ((r (ignore-errors (%avt-integer-type-range type))))
                     (when r
                       (dolist (v vars)
                         (when (symbolp v) (push (cons v r) types)))))))))))
    (values types specials)))

(defun %avt-strip-decls (body)
  (loop while (and (consp body) (consp (car body)) (eq (caar body) 'declare))
        do (pop body))
  body)

(defmacro %avt-with-binding ((sym cell) &body body)
  "Run BODY with SYM bound to CELL, and no symbol macro of that name visible."
  `(let ((*avt-scope* (cons (list* :var ,sym ,cell) *avt-scope*))
         (*symbol-macros* (if (assoc ,sym *symbol-macros* :test #'eq)
                              (remove ,sym *symbol-macros* :key #'car :test #'eq)
                              *symbol-macros*)))
     ,@body))

(defun %avt-bind-cells (syms inits decl-types specials)
  "Cells for the variables SYMS with the init IRs INITS."
  (loop for s in syms
        for init in inits
        collect (let ((special (or (member s specials :test #'eq)
                                   (global-special-p s))))
                  (%avt-cell s (list init)
                             (and (not special) (cdr (assoc s decl-types :test #'eq)))
                             special))))

(defun %avt-shadow-specials (specials forms)
  "Walk FORMS (no declarations) with each of SPECIALS, names declared special
   there, bound to an unknown cell: a reference to one is the dynamic variable,
   not a binding of the walk."
  (if (null specials)
      (%avt-progn forms)
      (%avt-with-binding ((car specials) (%avt-cell (car specials) nil nil t))
        (%avt-shadow-specials (cdr specials) forms))))

(defun %avt-body (body)
  "Walk BODY, which may start with declarations."
  (%avt-shadow-specials (nth-value 1 (%avt-decls body)) (%avt-strip-decls body)))

(defun %avt-progn (forms)
  "Walk FORMS in order; the IR of the last one (:TOP for none)."
  (let ((ir :top))
    (dolist (f forms ir)
      (unless (and (consp f) (eq (car f) 'declare))
        (setf ir (%avt-form f))))))

(defun %avt-wide-integer-declared-p (var body)
  "True when a leading declaration of BODY gives VAR an integer type with no upper
   bound (INTEGER, UNSIGNED-BYTE, SIGNED-BYTE). Such a variable bound to a word
   variable is read as the word, as an inlined function's parameter of that type
   is."
  (dolist (form body nil)
    (unless (and (consp form) (eq (car form) 'declare)) (return nil))
    (dolist (d (cdr form))
      (when (and (consp d) (eq (car d) 'type)
                 (member (cadr d) '(integer unsigned-byte signed-byte))
                 (member var (cddr d) :test #'eq))
        (return-from %avt-wide-integer-declared-p t)))))

(defvar *avt-real-vars* nil
  "Variables the walk has bound to a value known to be a real number.")

(defun %avt-real-form-p (form)
  "True when FORM is statically a real number (never complex), judged from its
   shape and the variables in *AVT-REAL-VARS*."
  (cond ((symbolp form) (and form (member form *avt-real-vars* :test #'eq) t))
        ((atom form) (realp form))
        (t (let ((head (car form)))
             (and (symbolp head)
                  (not (local-function-entry head))
                  (cond ((member head '(float truncate floor ceiling round mod rem
                                        ffloor ftruncate fceiling fround length abs))
                         t)
                        ((eq head 'aref)
                         (and (numeric-array-aref-float-kind form) t))
                        ((member head '(+ - * / 1+ 1- min max))
                         (and (cdr form) (listp (cdr form))
                              (every #'%avt-real-form-p (cdr form))))
                        (t nil)))))))

(defun %avt-double-contagion-p (val var)
  "True when VAL is a sum or difference of VAR and real numbers that names VAR
   as an operand: with VAR a double-float the result is one too."
  (and (consp val)
       (member (car val) '(+ -))
       (listp (cdr val))
       (cdr val)
       (member var (cdr val) :test #'eq)
       (every (lambda (a) (or (eq a var) (%avt-real-form-p a))) (cdr val))))

(defun %avt-let (bindings body sequential-p)
  (let ((parsed (mapcar (lambda (b)
                          (cond ((symbolp b) (list b nil))
                                ((and (consp b) (symbolp (car b))) (list (car b) (cadr b)))
                                (t (%avt-give-up))))
                        bindings)))
    (multiple-value-bind (decl-types specials) (%avt-decls body)
      ;; An init read into a binding declared an integer type is read raw.
      (dolist (p parsed)
        (when (or (assoc (car p) decl-types :test #'eq)
                  (%avt-wide-integer-declared-p (car p) body)
                  (and (cadr p) (symbolp (cadr p)) (symbolp (car p)) (car p)
                       (%avt-only-the-int-uses-p (car p) body)))
          (%avt-mark-native (cadr p))))
      (labels ((bind-rest (ps)
                 (if (null ps)
                     (%avt-body body)
                     (let* ((p (car ps))
                            (cell (car (%avt-bind-cells
                                        (list (car p))
                                        (list (if (cadr p) (%avt-form (cadr p)) :top))
                                        decl-types specials))))
                       (%avt-with-binding ((car p) cell)
                         (let ((*avt-real-vars* (if (and (cadr p) (%avt-real-form-p (cadr p)))
                                                     (cons (car p) *avt-real-vars*)
                                                     (remove (car p) *avt-real-vars*)))
                               (*avt-inits* (if (and (cadr p) (symbolp (car p)) (car p))
                                                (cons (list (car p) (cadr p) cell) *avt-inits*)
                                                *avt-inits*)))
                           (bind-rest (cdr ps))))))))
        (if sequential-p
            (bind-rest parsed)
            (let* ((inits (mapcar (lambda (p) (if (cadr p) (%avt-form (cadr p)) :top)) parsed))
                   (cells (%avt-bind-cells (mapcar #'car parsed) inits decl-types specials))
                   (*avt-nonneg* (append (%avt-nonneg-counters parsed cells body) *avt-nonneg*))
                   (*avt-counted-tagbody* (or (%avt-counted-loop parsed body cells) *avt-counted-tagbody*))
                   (*avt-required-reals* (append (loop for p in parsed
                                                  for c in cells
                                                  when (and (consp (cadr p)) (symbolp (car (cadr p)))
                                                            (car (cadr p))
                                                            (string= (symbol-name (car (cadr p)))
                                                                     "%REQUIRE-REAL"))
                                                    collect (cons (car p) c))
                                            *avt-required-reals*))
                   (*avt-inits* (append (loop for p in parsed
                                              for c in cells
                                              when (and (cadr p) (symbolp (car p)) (car p))
                                                collect (list (car p) (cadr p) c))
                                        *avt-inits*))
                   (*avt-temps* (append (loop for p in parsed
                                              for c in cells
                                              when (and (cadr p) (symbolp (car p)) (car p)
                                                        (null (symbol-package (car p))))
                                                collect (list (car p) (cadr p) c))
                                        *avt-temps*)))
              (labels ((enter (ps cs)
                         (if (null ps)
                             (let ((*avt-real-vars*
                                     (append (loop for p in parsed
                                                   when (and (cadr p) (%avt-real-form-p (cadr p)))
                                                     collect (car p))
                                             (remove-if (lambda (v) (assoc v parsed :test #'eq))
                                                        *avt-real-vars*))))
                               (%avt-body body))
                             (%avt-with-binding ((car (car ps)) (car cs))
                               (enter (cdr ps) (cdr cs))))))
                (enter parsed cells))))))))

(defun %avt-counter-assigned-p (var forms)
  "True when FORMS assign VAR other than by the step the counting macros write:
   (SETQ VAR (%DOTIMES-1+ VAR)) or (SETQ VAR (%INDUCTION-NEXT VAR DELTA))."
  (labels ((step-p (x)
             (and (consp x) (eq (car x) 'setq) (consp (cdr x)) (eq (cadr x) var)
                  (consp (cddr x)) (null (cdddr x))
                  (let ((v (caddr x)))
                    (and (consp v) (symbolp (car v))
                         (member (symbol-name (car v)) '("%DOTIMES-1+" "%INDUCTION-NEXT")
                                 :test #'string=)
                         (consp (cdr v)) (eq (cadr v) var)))))
           (walk (x)
             (cond ((atom x) nil)
                   ((eq (car x) 'quote) nil)
                   ((step-p x) nil)
                   ((and (symbolp (car x))
                         (member (car x) '(setq setf psetq psetf incf decf push pop pushnew shiftf
                                           rotatef multiple-value-setq remf))
                         (member var (cdr x)))
                    t)
                   (t (or (walk (car x)) (walk (cdr x)))))))
    (walk forms)))

(defun %avt-counted-loop (parsed body &optional cells)
  "(TAGBODY-FORM . TRIPS) when BODY, a LET body, is the loop DOTIMES makes of PARSED: its one
   TAGBODY has the loop tag as its only tag, the counter has a literal init and a positive
   constant step (%INDUCTION), nothing assigns it but that step, and the limit variable
   (a binding of PARSED) has a proven integer range, so the body runs at most TRIPS times."
  (let ((specs '()) (forms '()))
    (dolist (form body)
      (if (and (consp form) (eq (car form) 'declare) (null forms))
          (dolist (d (cdr form))
            (when (and (consp d) (symbolp (car d)) (string= (symbol-name (car d)) "%INDUCTION")
                       (consp (cdr d)) (consp (cddr d)) (consp (cdddr d))
                       (integerp (caddr d)) (plusp (caddr d)) (symbolp (cadddr d)))
              (push d specs)))
          (push form forms)))
    (setq forms (nreverse forms))
    (when (and (= (length specs) 1) (= (length forms) 1)
               (consp (car forms)) (eq (car (car forms)) 'tagbody)
               (= 1 (count-if #'atom (cdr (car forms)))))
      (let* ((d (car specs)) (var (cadr d)) (delta (caddr d)) (limit (cadddr d))
             (vb (assoc var parsed :test #'eq)) (lb (assoc limit parsed :test #'eq)))
        (when (and vb lb (integerp (cadr vb)) (cadr lb)
                   (not (%avt-counter-assigned-p var (cdr (car forms)))))
          (let ((r (expr-int-range (cadr lb))))
            (when (and (consp r) (range-fits-int64-p r))
              (let ((trips (max 0 (ceiling (- (cdr r) (cadr vb)) delta))))
                ;; The counter itself runs from its init in steps of DELTA for TRIPS passes.
                (when (and cells (plusp trips))
                  (let ((c (nth (position vb parsed :test #'eq) cells)))
                    (when (and c (not (svref c 3)))
                      (setf (svref c 1) (cons (cadr vb) (+ (cadr vb) (* (1- trips) delta)))))))
                (cons (car forms) trips)))))))))

(defun %avt-nonneg-counters (parsed cells body)
  "The (SYM . CELL) of the bindings in PARSED that are counting variables of a DOTIMES: a
   literal non-negative init, a positive constant step declared by (%INDUCTION VAR DELTA ...),
   and no assignment in BODY but that step. Such a variable is never below its init."
  (let ((specs '()))
    (dolist (form body)
      (unless (and (consp form) (eq (car form) 'declare)) (return))
      (dolist (d (cdr form))
        (when (and (consp d) (symbolp (car d)) (string= (symbol-name (car d)) "%INDUCTION")
                   (consp (cdr d)) (consp (cddr d))
                   (integerp (caddr d)) (plusp (caddr d)))
          (push (cadr d) specs))))
    (loop for p in parsed
          for c in cells
          when (and (member (car p) specs :test #'eq)
                    (integerp (cadr p)) (>= (cadr p) 0)
                    (not (%avt-counter-assigned-p (car p) (%avt-strip-decls body))))
            collect (cons (car p) c))))

(defun %avt-lambda-vars (ll)
  "The variables a lambda list binds, and its init forms in order, as
   (VALUES VARS INITS)."
  (let ((vars '()) (inits '()))
    (do ((l ll (cdr l)))
        ((not (consp l)))
      (let ((p (car l)))
        (cond ((member p lambda-list-keywords))
              ((symbolp p) (push p vars))
              ((consp p)
               (let ((v (car p)))
                 (cond ((symbolp v) (push v vars))
                       ((and (consp v) (consp (cdr v)) (symbolp (cadr v)))
                        (push (cadr v) vars))
                       (t (%avt-give-up))))
               (when (consp (cdr p))
                 (push (cadr p) inits)
                 (when (and (consp (cddr p)) (symbolp (caddr p)))
                   (push (caddr p) vars))))
              (t (%avt-give-up)))))
    (when (and ll (atom (last ll)) (cdr (last ll)) (symbolp (cdr (last ll))))
      (push (cdr (last ll)) vars))
    (values (nreverse vars) (nreverse inits))))

(defun %avt-lambda (ll body)
  "Walk a function: its parameters are unknown inside it."
  (multiple-value-bind (vars inits) (%avt-lambda-vars ll)
   (let ((*avt-trips* (and *avt-trips* :inf)))
    (labels ((enter (vs)
               (if (null vs)
                   (progn (dolist (i inits) (%avt-form i))
                          (%avt-body body))
                   (%avt-with-binding ((car vs) (%avt-cell (car vs) nil nil t))
                     (enter (cdr vs))))))
      (enter vars)
      :top))))

(defun %avt-mark-native (form)
  "Record that FORM, when it is a variable bound in the walk, is read as a raw
   integer."
  (when (and form (symbolp form))
    (let ((e (%avt-lookup-var form)))
      (when (and e (eq (cadr e) form) (cddr e))
        (incf (svref (cddr e) 5))))))

(defun %avt-macro-expansion-for-uses (form)
  "The expansion of FORM when it is a call of a global macro that expands without asking about the
   environment, else NIL."
  (let ((head (car form)))
    (and (symbolp head) head (listp (cdr form)) (null (cdr (last form)))
         (not (member head (quote (the quote function lambda declare))))
         (not (special-operator-p head))
         (not (%avt-local-fn-p head))
         (not (macrolet-shadowed-p head))
         (let ((expander (find-macro-expander head)))
           (and expander
                (not (%global-macro-takes-environment-p head expander))
                (multiple-value-bind (exp hits) (%walker-macroexpand form expander :none)
                  (and exp (null hits) (not (equal exp form)) exp)))))))

(defun %avt-only-the-int-uses-p (p forms)
  "True when P occurs in FORMS, and every occurrence is the operand of a
   (THE <integer type> P): the expansion reads it raw. A call of a global macro is looked through its
   expansion ((%and a mask) is (the fixnum (logand (the fixnum a) ...)) in closure-common and cxml): this
   only decides whether a raw slot pays, it proves nothing."
  (let ((seen nil) (budget 400))
    (labels ((walk (f)
               (cond ((eq f p) (return-from %avt-only-the-int-uses-p nil))
                     ((atom f) nil)
                     ((let ((exp (and (member p (cdr f) :test (function eq)) (%avt-macro-expansion-for-uses f))))
                        (when (and exp (> (decf budget) 0))
                          (walk exp)
                          t)))
                     ((and (eq (car f) 'the) (consp (cdr f)) (consp (cddr f))
                           (eq (caddr f) p) (null (cdddr f))
                           (%avt-integer-type-range (cadr f)))
                      (setq seen t))
                     ((eq (car f) 'quote) nil)
                     (t (loop for x on f
                              do (walk (car x))
                                 (when (and (cdr x) (atom (cdr x)))
                                   (walk (cdr x))))))))
      (mapc #'walk forms))
    seen))

(defun %avt-mark-inline-int-args (head args)
  "For a call (HEAD ARGS...) to an INLINE function, mark the arguments passed to
   parameters its definition declares an integer type: substituted, the body
   binds them raw."
  (let ((def (and (not (member head *notinline-functions*))
                  (gethash head *inline-defs*))))
    (when (and def (listp (car def)) (every #'symbolp (car def))
               (notany (lambda (p) (member p lambda-list-keywords)) (car def))
               (= (length (car def)) (length args)))
      (let ((types (%avt-decls (cdr def))))
        (loop for p in (car def)
              for a in args
              when (assoc p types :test #'eq)
                do (%avt-mark-native a))))))

(defun %avt-ir-mentions-cell-p (ir cell)
  (cond ((atom ir) nil)
        ((and (eq (car ir) :cell) (eq (cdr ir) cell)) t)
        (t (or (%avt-ir-mentions-cell-p (car ir) cell) (%avt-ir-mentions-cell-p (cdr ir) cell)))))

(defun %avt-accumulate (sym ir)
  "IR, the value assigned to SYM, as an accumulation (:ACC OTHER TRIPS SIGN) when it is
   (+ SYM OTHER) or (- SYM OTHER) with OTHER not reading SYM, and the form runs at most
   a counted number of times: then SYM gains at most TRIPS times OTHER's range. (* SYM OTHER) is
   (:ACCMUL OTHER TRIPS): SYM is multiplied by at most OTHER's top, TRIPS times (see %AVT-SOLVE)."
  (let* ((e (%avt-lookup-var sym))
         (cell (and e (eq (cadr e) sym) (cddr e))))
    (if (and cell (numberp *avt-trips*) (consp ir) (eq (car ir) :op)
             (member (cadr ir) '(+ - *)) (= (length ir) 4))
        (let ((a (caddr ir)) (b (cadddr ir)))
          (flet ((self-p (x) (and (consp x) (eq (car x) :cell) (eq (cdr x) cell))))
            (cond ((and (self-p a) (not (%avt-ir-mentions-cell-p b cell)))
                   (if (eq (cadr ir) '*)
                       (list :accmul b *avt-trips*)
                       (list :acc b *avt-trips* (if (eq (cadr ir) '+) 1 -1))))
                  ((and (member (cadr ir) '(+ *)) (self-p b) (not (%avt-ir-mentions-cell-p a cell)))
                   (if (eq (cadr ir) '*)
                       (list :accmul a *avt-trips*)
                       (list :acc a *avt-trips* 1)))
                  (t ir))))
        ir)))

(defun %avt-assign (sym ir)
  (let ((e (%avt-lookup-var sym)))
    (when e
      (let ((cell (cddr e)))
        (if (eq (cadr e) sym)
            (push ir (svref cell 2))
            (setf (svref cell 3) t))))))

(defun %avt-symbol-macro (sym)
  "(VALUES EXPANSION FOUND) for SYM as a symbol macro at this point of the walk."
  (let ((sm (assoc sym *symbol-macros* :test #'eq)))
    (cond (sm (values (cdr sm) t))
          ((%avt-lookup-var sym) (values nil nil))
          (t (lookup-symbol-macro sym)))))

(defparameter +avt-ops+
  '(+ - * 1+ 1- logand logior logxor lognot ash mod min max)
  "The operators whose result range the walk computes from its arguments'.")

(defvar *avt-inline-stack* nil
  "The local functions whose bodies the walk is inside as substituted calls.")

(defun %avt-flet-entries (defs inline-names)
  "Scope entries for the functions of an FLET. One declared INLINE carries
   (PARAMS BODY SCOPE SNAPSHOT): its call is walked as its body, in the scope
   of the definition (see %AVT-INLINE-CALL)."
  (mapcar (lambda (d)
            (let ((name (car d)) (params (cadr d)))
              (if (and (member name inline-names :test #'eq)
                       (symbolp name)
                       (listp params)
                       (every #'symbolp params)
                       (notany (lambda (p) (member p lambda-list-keywords)) params))
                  (let ((snapshot (%local-inline-snapshot (cddr d) (cons name params))))
                    (if (eq snapshot :refuse)
                        (list :fn name)
                        (list :fn name params (cddr d) *avt-scope* snapshot)))
                  (list :fn name))))
          defs))

(defun %avt-local-fn-entry (name)
  (dolist (e *avt-scope* nil)
    (when (and (eq (car e) :fn) (equal (cadr e) name)) (return e))))

(defun %avt-inline-call (entry args)
  "The IR of a call to the INLINE local function of ENTRY: its body walked with
   the parameters bound to the arguments' IRs, in the scope where it was
   written. NIL when the call cannot be walked that way."
  (destructuring-bind (name params body scope snapshot) (cdr entry)
    (when (and (= (length params) (length args))
               (not (member name *avt-inline-stack* :test #'equal))
               (%local-inline-env-matches-p snapshot))
      (let ((irs (mapcar #'%avt-form args)))
        (multiple-value-bind (decl-types specials) (%avt-decls body)
          (loop for p in params
                for a in args
                when (assoc p decl-types :test #'eq) do (%avt-mark-native a))
          (let* ((*avt-inline-stack* (cons name *avt-inline-stack*))
                 (*avt-scope* scope)
                 (cells (%avt-bind-cells params irs decl-types specials))
                 (ir (labels ((enter (ps cs)
                                (if (null ps)
                                    (%avt-shadow-specials
                                     (remove-if (lambda (s) (member s params)) specials)
                                     (list `(block ,name ,@(%avt-strip-decls body))))
                                    (%avt-with-binding ((car ps) (car cs))
                                      (enter (cdr ps) (cdr cs))))))
                       (enter params cells))))
            (loop for c in cells
                  for a in args
                  when (plusp (svref c 5)) do (%avt-mark-native a))
            ir))))))

(defun %avt-struct-set-raw-int-p (args)
  "True when ARGS are those of (DOTCL-INTERNAL::%STRUCT-SET OBJ INDEX VALUE 'NAME) and slot INDEX of structure NAME
   is stored as a raw int64: the store takes a raw VALUE."
  (and (= (length args) 4) (integerp (second args))
       (let ((name (and (consp (fourth args)) (eq (car (fourth args)) 'quote) (cadr (fourth args)))))
         (and name (symbolp name)
              (let* ((info (gethash name *struct-info*))
                     (slot (and info (nth (second args) (getf info :slots)))))
                (and slot (eql (%slot-raw-kind slot) 0)))))))

(defun %avt-check-slot-type-int-p (args)
  "True when ARGS are those of (%CHECK-SLOT-TYPE VALUE 'TYPE ...) with TYPE an integer range within int64:
   the check reads VALUE raw."
  (and (>= (length args) 2) (consp (second args)) (eq (car (second args)) 'quote)
       (let ((r (ignore-errors (declared-integer-range (cadr (second args))))))
         (and r (range-fits-int64-p r)))))

(defvar *avt-slot-range* nil)

(defun %avt-call (head args)
  (cond
    ((and (symbolp head) (string= (symbol-name head) "%STRUCT-SET") (%avt-struct-set-raw-int-p args))
     (%avt-mark-native (third args))
     (dolist (a args) (%avt-form a))
     :top)
    ((and (symbolp head) (string= (symbol-name head) "%CHECK-SLOT-TYPE") (%avt-check-slot-type-int-p args))
     (%avt-mark-native (first args))
     (dolist (a args) (%avt-form a))
     :top)
    ((%avt-local-fn-p head)
     (let ((e (%avt-local-fn-entry head)))
       (or (and e (cddr e) (%avt-inline-call e args))
           (progn (dolist (a args) (%avt-form a))
                  :top))))
    ((and (member head +avt-ops+) (not (macrolet-shadowed-p head)))
     (mapc #'%avt-mark-native args)
     (let ((irs (mapcar #'%avt-form args)))
       (if (and (member head '(+ - * logand logior logxor min max)) (cddr irs))
           (reduce (lambda (a b) (list :op head a b)) irs)
           (cons :op (cons head irs)))))
    ((and (eq head 'ldb) (= (length args) 2)
          (consp (car args)) (eq (car (car args)) 'byte)
          (integerp (cadr (car args))) (<= 0 (cadr (car args)) 64))
     (%avt-form (caddr (car args)))
     (%avt-mark-native (cadr args))
     (%avt-form (cadr args))
     (list* :k 0 (1- (ash 1 (cadr (car args))))))
    ;; (%AREF-SET ARRAY INDEX... VALUE), what (SETF (AREF ...)) expands to: the indices are read like AREF's.
    ((and (symbolp head) (string= (symbol-name head) "%AREF-SET") (cddr args))
     (mapc #'%avt-mark-native (cdr (butlast args)))
     (dolist (a args) (%avt-form a))
     :top)
    ((eq head 'aref)
     (let ((arr (car args)))
       (mapc #'%avt-mark-native (cdr args))
       (dolist (a args) (%avt-form a))
       (if (and arr (symbolp arr) (not (%avt-lookup-var arr))
                (not (nth-value 1 (%avt-symbol-macro arr))))
           (%avt-k (%avt-outer-range `(aref ,arr ,@(mapcar (lambda (i) (declare (ignore i)) 0)
                                                          (cdr args)))))
           :top)))
    ;; A read of an (UNSIGNED-BYTE 64) structure slot: the slot's declared type
    ;; bounds it, though the accessor's return type is not recorded.
    ;; A read of a structure slot declared an integer type that fits int64: the slot's range.
    ((and (symbolp head) head (= (length args) 1) (not (%avt-local-fn-p head))
          (not (macrolet-shadowed-p head))
          (boundp '*struct-accessor-types*)
          (let ((ty (gethash head *struct-accessor-types*)))
            (and ty (let ((r (ignore-errors (declared-integer-range ty))))
                      (and r (range-fits-int64-p r) (setq *avt-slot-range* r))))))
     (%avt-form (car args))
     (%avt-k *avt-slot-range*))
    ((and (symbolp head) head (= (length args) 1) (symbolp (car args))
          (not (function-return-type head))
          (%u64-struct-slot-ref (cons head args)))
     (%avt-form (car args))
     (%avt-k (cons 0 +u64-mask+)))
    (t
     (let ((ret (function-return-type head))
           (inl nil))
       (cond
         ((setq inl (maybe-expand-inline head (cons head args)))
          (let ((ir (%avt-form inl))
                (r (and ret (%avt-integer-type-range ret))))
            (if r (list* :meet ir r) ir)))
         ((and ret (%avt-integer-type-range ret))
          (%avt-mark-inline-int-args head args)
          (dolist (a args) (%avt-form a))
          (%avt-k (%avt-integer-type-range ret)))
         (t (when (or (member head +native-int-ops+)
                      (member head '(logandc1 logandc2 lognand lognor logeqv
                                     logorc1 logorc2 logcount integer-length)))
              (mapc #'%avt-mark-native args))
            (dolist (a args) (%avt-form a))
            :top))))))

(defun %avt-cond (clauses)
  "The IR of (COND . CLAUSES): the union of the values of the clauses, and NIL (unknown) when no
   clause need be taken. The test of a clause is walked for what it reads and assigns; a clause
   (TEST) alone is worth TEST's value."
  (if (null clauses)
      :top
      (let ((c (car clauses)))
        (unless (and (consp c) (null (cdr (last c)))) (%avt-give-up))
        (let ((test (%avt-form (car c))))
          (if (cdr c)
              (let* ((a (%avt-progn (cdr c)))
                     (b (%avt-cond (cdr clauses))))
                (list :u a b))
              (list :u test (%avt-cond (cdr clauses))))))))

(defun %avt-case (args)
  "The IR of (CASE KEY . CLAUSES): KEY is walked, then the union of the clause bodies, with NIL
   (unknown) when no clause need be taken (no T / OTHERWISE clause)."
  (when (or (null args) (not (listp (cdr args)))) (%avt-give-up))
  (%avt-form (car args))
  (let ((acc nil) (default nil))
    (dolist (c (cdr args))
      (unless (and (consp c) (null (cdr (last c)))) (%avt-give-up))
      (when (member (car c) '(t otherwise)) (setf default t))
      (let ((ir (if (cdr c) (%avt-progn (cdr c)) :top)))
        (setf acc (if acc (list :u acc ir) ir))))
    (let ((res (or acc :top)))
      (if default res (list :u res :top)))))

(defun %avt-form (form)
  "Walk FORM, recording what it assigns; its IR."
  (when (<= (decf *avt-budget*) 0) (%avt-give-up))
  (cond
    ((integerp form) (list* :k form form))
    ((and form (symbolp form) (not (eq form t)) (not (keywordp form)))
     (multiple-value-bind (exp found) (%avt-symbol-macro form)
       (if found
           (%avt-form exp)
           (let ((e (%avt-lookup-var form)))
             (cond (e (if (eq (cadr e) form)
                          (let ((c (cddr e)))
                            (when c (incf (svref c 6)))
                            (cons :cell c))
                          :top))
                   ((foldable-constant-symbol-p form)
                    (let ((v (symbol-value form)))
                      (if (integerp v) (list* :k v v) :top)))
                   (t (%avt-k (%avt-outer-range form))))))))
    ((atom form) :top)
    ((not (%stack-space-available-p)) (%avt-give-up))
    (t
     (let ((head (car form)) (args (cdr form)))
       (unless (listp args) (%avt-give-up))
       (case head
         (quote (let ((v (car args))) (if (integerp v) (list* :k v v) :top)))
         ((progn eval-when)
          (%avt-progn (if (eq head 'eval-when) (cdr args) args)))
         (locally (%avt-body args))
         (if (%avt-form (car args))
             (let ((a (%avt-form (cadr args)))
                   (b (if (cddr args) (%avt-form (caddr args)) :top)))
               (list :u a b)))
         (cond (%avt-cond args))
         (case (%avt-case args))
         (setq
          (let ((ir :top))
            (loop for (var val) on args by #'cddr
                  do (unless (and var (symbolp var)) (%avt-give-up))
                     (multiple-value-bind (exp found) (%avt-symbol-macro var)
                       (if found
                           (setf ir (%avt-form `(setf ,exp ,val)))
                           (progn
                             (when *avt-assignment-hook*
                               (funcall *avt-assignment-hook* var val))
                             (let ((v (%avt-accumulate var (%avt-assigned-value var val))))
                               (%avt-assign var v)
                               (setf ir v))))))
            ir))
         ((let let*) (%avt-let (car args) (cdr args) (eq head 'let*)))
         (the
          (let ((ir (%avt-form (cadr args)))
                (r (ignore-errors (%avt-integer-type-range (car args)))))
            (when r (%avt-mark-native (cadr args)))
            (if r (%avt-k r) ir)))
         (block
          (let ((cell (%avt-cell nil nil)))
            (let ((last (let ((*avt-scope* (cons (list* :block (car args) cell) *avt-scope*))
                              (*inlining-stack* (inline-guard-stack (car args))))
                          (%avt-progn (cdr args)))))
              (list :u last (cons :cell cell)))))
         (return-from
          (let ((ir (if (cdr args) (%avt-form (cadr args)) :top))
                (e (dolist (e *avt-scope* nil)
                     (when (and (eq (car e) :block) (eq (cadr e) (car args))) (return e)))))
            (when e (push ir (svref (cddr e) 2)))
            :top))
         (tagbody
          (let ((*avt-go-watch*
                  (mapcar (lambda (w) (cons (remove-if (lambda (tag) (member tag args)) (car w))
                                            (cdr w)))
                          *avt-go-watch*))
                (*avt-trips* (cond ((null *avt-trips*) nil)
                                   ((and *avt-counted-tagbody* (eq form (car *avt-counted-tagbody*))
                                         (numberp *avt-trips*))
                                    (* *avt-trips* (cdr *avt-counted-tagbody*)))
                                   (t :inf)))
                (*avt-counted-tagbody* nil))
            (dolist (f args) (unless (atom f) (%avt-form f))))
          :top)
         (go (dolist (w *avt-go-watch*)
               (when (member (car args) (car w)) (setf (car (cdr w)) t)))
             :top)
         ((catch throw unwind-protect multiple-value-call progv)
          (let ((irs (mapcar #'%avt-form args)))
            (if (eq head 'unwind-protect) (car irs) :top)))
         (multiple-value-prog1
          (let ((irs (mapcar #'%avt-form args))) (car irs)))
         (load-time-value :top)
         (function
          (let ((f (car args)))
            (when (and (consp f) (eq (car f) 'lambda))
              (%avt-lambda (cadr f) (cddr f)))
            :top))
         ((flet labels)
          (let ((defs (car args)))
            (when (%flet-macro-shadows defs) (%avt-give-up))
            (let ((fn-scope (append (if (eq head 'flet)
                                        (%avt-flet-entries defs (extract-inline (cdr args)))
                                        (mapcar (lambda (d) (list :fn (car d))) defs))
                                    *avt-scope*)))
              (dolist (d defs)
                (let ((*avt-scope* (if (eq head 'labels) fn-scope *avt-scope*)))
                  (%avt-lambda (cadr d) (cddr d))))
              (let ((*avt-scope* fn-scope))
                (%avt-body (cdr args))))))
         (macrolet
          (let ((defs (car args)))
            (let ((*macroexpand-scope* (cons defs *macroexpand-scope*))
                  (*macrolet-shadowed* (append (mapcar #'car defs) *macrolet-shadowed*))
                  (*lexical-operators* (%macrolet-lexical-operators
                                        defs
                                        (mapcar (lambda (d) (%eval-macrolet-expander (cadr d) (cddr d) (car d)))
                                                defs))))
              (%avt-body (cdr args)))))
         (symbol-macrolet
          (let ((*symbol-macros* (append (mapcar (lambda (b) (cons (car b) (cadr b))) (car args))
                                         *symbol-macros*)))
            (%avt-body (cdr args))))
         (t
          (let ((exp (and (symbolp head)
                          (not (%avt-local-fn-p head))
                          (not (%typed-vector-struct-read form))
                          (let ((expander (find-macro-expander head)))
                            (and expander
                                 (if (%global-macro-takes-environment-p head expander)
                                     ;; A macro that takes &ENVIRONMENT (ITERATE's ITER) is expanded
                                     ;; with the walk's environment when its body does not ask the
                                     ;; environment about declarations; an expansion that depended on
                                     ;; more than that, or that resolved a global symbol macro, gives
                                     ;; the walk up as before.
                                     (multiple-value-bind (exp hits analysis-only)
                                         (%walker-macroexpand-env form expander :none)
                                       (when (or (null exp) hits analysis-only) (%avt-give-up))
                                       exp)
                                     (multiple-value-bind (exp hits)
                                         (%walker-macroexpand form expander :none)
                                       ;; A global symbol macro resolved as a place:
                                       ;; the name may be a binding of the walk.
                                       (when (or (null exp) hits) (%avt-give-up))
                                       exp)))))))
            (cond
              ((and exp (not (equal exp form))) (%avt-form exp))
              ((and (consp head) (eq (car head) 'lambda))
               (dolist (a args) (%avt-form a))
               (%avt-lambda (cadr head) (cddr head)))
              ((not (symbolp head)) (%avt-give-up))
              ((and (not (%avt-local-fn-p head)) (%typed-vector-struct-read form))
               (%avt-form (%typed-vector-struct-read form)))
              ((special-operator-p head) (%avt-give-up))
              ((and (gethash head *compile-form-handlers*)
                    (not (fboundp head)))
               (cond ((eq head '%dotimes-1+)
                      (list :op '1+ (%avt-form (car args))))
                     ;; %REQUIRE-REAL returns its argument, a real number: the value is unknown.
                     ((string= (symbol-name head) "%REQUIRE-REAL")
                      (dolist (a args) (%avt-form a))
                      :top)
                     (t (%avt-give-up))))
              (t (%avt-call head args))))))))))

;;; --- Solving ---

(defun %avt-bounded (r)
  (if (and (consp r)
           (or (> (abs (car r)) +avt-bound+) (> (abs (cdr r)) +avt-bound+)))
      nil
      r))

(defun %avt-range-op (op rs)
  "The range of (OP ARG...) for the known ranges RS of the arguments, or NIL."
  (let ((a (first rs)) (b (second rs)))
    (%avt-bounded
     (case op
       ((+ *) (if b (range-arith op a b) a))
       (- (if b (range-arith '- a b) (cons (- (cdr a)) (- (car a)))))
       (1+ (cons (1+ (car a)) (1+ (cdr a))))
       (1- (cons (1- (car a)) (1- (cdr a))))
       ((logior logxor logand)
        (cond ((null b) a)
              ((and (>= (car a) 0) (>= (car b) 0) (not (eq op 'logand)))
               (cons 0 (1- (ash 1 (max (integer-length (cdr a))
                                       (integer-length (cdr b)))))))
              ;; Two values of N bits and a sign give one of N bits and a sign.
              (t (let ((n (max (integer-length (car a)) (integer-length (cdr a))
                               (integer-length (car b)) (integer-length (cdr b)))))
                   (cons (- (ash 1 n)) (1- (ash 1 n)))))))
       (lognot (cons (- -1 (cdr a)) (- -1 (car a))))
       (ash (and b (<= -256 (car b)) (<= (cdr b) 256)
                 (let ((v (list (ash (car a) (car b)) (ash (car a) (cdr b))
                                (ash (cdr a) (car b)) (ash (cdr a) (cdr b)))))
                   (cons (reduce #'min v) (reduce #'max v)))))
       (mod (and b (= (car b) (cdr b)) (> (car b) 0) (cons 0 (1- (car b)))))
       (min (if b (cons (min (car a) (car b)) (min (cdr a) (cdr b))) a))
       (max (if b (cons (max (car a) (car b)) (max (cdr a) (cdr b))) a))
       (t nil)))))

(defun %avt-cell-value (c)
  (cond ((svref c 1))
        ((svref c 3) nil)
        (t (svref c 4))))

(defun %avt-eval (ir)
  "The range of IR under the current cell ranges: (LO . HI), :EMPTY when it
   has no value yet, NIL when unknown."
  (cond
    ((eq ir :top) nil)
    ((eq (car ir) :k) (cdr ir))
    ((eq (car ir) :none) :empty)
    ((member (car ir) '(:acc :accmul)) nil)
    ((eq (car ir) :cell) (%avt-cell-value (cdr ir)))
    ((eq (car ir) :meet)
     (let ((a (%avt-eval (second ir))) (k (cddr ir)))
       (cond ((null a) k)
             ((eq a :empty) a)
             ((or (> (car a) (cdr k)) (< (cdr a) (car k))) k)
             (t (cons (max (car a) (car k)) (min (cdr a) (cdr k)))))))
    ((eq (car ir) :u)
     (let ((a (%avt-eval (second ir))) (b (%avt-eval (third ir))))
       (cond ((or (null a) (null b)) nil)
             ((eq a :empty) b)
             ((eq b :empty) a)
             (t (cons (min (car a) (car b)) (max (cdr a) (cdr b)))))))
    ((eq (car ir) :op)
     (let ((rs (mapcar #'%avt-eval (cddr ir))))
       (if (eq (second ir) 'logand)
           ;; LOGAND with a non-negative value stays below it, whatever the
           ;; other operand is.
           (let ((nonneg (remove-if-not (lambda (r) (and (consp r) (>= (car r) 0))) rs)))
             (cond (nonneg (cons 0 (reduce #'min (mapcar #'cdr nonneg))))
                   ((member nil rs) nil)
                   ((member :empty rs) :empty)
                   (t (%avt-range-op 'logand rs))))
           (cond ((member nil rs) nil)
                 ((member :empty rs) :empty)
                 (t (%avt-range-op (second ir) rs))))))
    (t nil)))

(defun %avt-solve (cells)
  "Solve the ranges of CELLS: each grows to cover its sources until nothing
   changes. A cell still growing after the first rounds becomes unknown, so
   the solve ends. True when it settled."
  (loop for round from 0 below (+ 8 (length cells))
        do (let ((changed nil))
             (dolist (c cells)
               (unless (or (svref c 1) (svref c 3))
                 (let ((new :empty) (accs '()))
                   (dolist (s (svref c 2))
                     (if (and (consp s) (member (car s) '(:acc :accmul)))
                         (push s accs)
                         (let ((r (%avt-eval s)))
                           (cond ((null r) (setf new nil) (return))
                                 ((eq r :empty))
                                 ((eq new :empty) (setf new r))
                                 (t (setf new (cons (min (car new) (car r))
                                                    (max (cdr new) (cdr r)))))))))
                   ;; Accumulations: each runs at most TRIPS times, so the value gains at most that
                   ;; many times the range of what is added (the operand never reads the variable).
                   (when (and accs (consp new))
                     (let ((lo (car new)) (hi (cdr new)) (factor 1)
                           (muls (find :accmul accs :key #'car)))
                       (dolist (a accs)
                         (if (eq (car a) :accmul)
                             ;; A multiplication by at most K, TRIPS times: the value ends at most
                             ;; K^TRIPS times what it was. Sound for a value that stays non-negative
                             ;; and a K of at least 1 (an interleaved addition is then multiplied
                             ;; too: the bound adds first, then multiplies).
                             (let ((kr (%avt-eval (second a))) (trips (third a)))
                               (if (and (consp kr) (>= (car kr) 1) (integerp trips) (<= 0 trips 16)
                                        (<= (cdr kr) 4096))
                                   (setf factor (* factor (expt (cdr kr) trips)))
                                   (progn (setf lo nil) (return))))
                             (let ((xr (%avt-eval (second a))) (trips (third a)) (sign (fourth a)))
                               (if (consp xr)
                                   (let ((xl (if (= sign 1) (car xr) (- (cdr xr))))
                                         (xh (if (= sign 1) (cdr xr) (- (car xr)))))
                                     (when (and muls (< xl 0)) (setf lo nil) (return))
                                     (setf lo (+ lo (* trips (min 0 xl)))
                                           hi (+ hi (* trips (max 0 xh)))))
                                   (progn (setf lo nil) (return))))))
                       (when (and lo muls)
                         (if (>= lo 0)
                             (setf hi (* hi factor))
                             (setf lo nil)))
                       (setf new (and lo (cons lo hi)))))
                   (when (and accs (eq new :empty)) (setf new nil))
                   (setf new (%avt-bounded new))
                   (unless (equal new (svref c 4))
                     (setf changed t)
                     (if (or (null new) (>= round 4))
                         (setf (svref c 3) t)
                         (setf (svref c 4) new))))))
             (unless changed (return t)))
        finally (return nil)))

(defun %avt-var-declared-p (var body)
  "True when a leading declaration of BODY says anything about VAR's type."
  (dolist (form body nil)
    (unless (and (consp form) (eq (car form) 'declare)) (return nil))
    (dolist (d (cdr form))
      (when (and (consp d)
                 (not (member (car d) '(ignore ignorable dynamic-extent inline
                                        notinline optimize ftype))))
        (when (member var (if (eq (car d) 'type) (cddr d) (cdr d)) :test #'eq)
          (return-from %avt-var-declared-p t))))))

(defun %u64-wide-init-p (init)
  "True when INIT, walked on its own, is known to be an integer in [0, 2^64)
   that int64 cannot hold: an (UNSIGNED-BYTE 64) local or array element, or
   arithmetic of them such as the inline modular sums of a hash. A variable it
   initializes is then a candidate for the bits slot even when nothing assigns
   it; whose value fits int64 is the range promotion's business instead."
  (and init
       (or (consp init) (and (symbolp init) (u64-native-local-p init)))
       (let ((*avt-cells* nil)
             (*avt-scope* nil)
             (*avt-go-watch* nil)
             (*avt-budget* 2000))
         (catch '%avt-abort
           (let ((ir (%avt-form init)))
             (and (%avt-solve *avt-cells*)
                  (let ((r (%avt-eval ir)))
                    (and (consp r) (>= (car r) 0) (<= (cdr r) +u64-mask+)
                         (> (cdr r) +int64-max+)))))))))

;; A variable that only steps: bound to a small integer and assigned only (+ V k) / (- V k) for a
;; small constant k, in a loop whose trip count the solver cannot bound ((LOOP :WHILE (> POS LIM) ...
;; (DECF POS 2)): jzon's digit writers). Its range cannot be proved, so the solver gives it up and it
;; stays a boxed slot, every compare and subtraction a generic call. Declared FIXNUM it is an int64
;; slot whose steps are checked for overflow, as for any declared fixnum: the only difference is that
;; leaving the int64 range, which takes 2^43 steps of 2^20 from a start within 2^40, signals instead of
;; becoming a bignum.
(defparameter +avt-step-init-bound+ (expt 2 40))
(defparameter +avt-step-bound+ (expt 2 20))

(defun %avt-small-range-p (r bound)
  (and (consp r) (<= (- bound) (car r)) (<= (cdr r) bound)))

(defun %avt-step-source-p (s c)
  "True when the source IR S of cell C is a step: (+ C k), (+ k C), (- C k) or an accumulation
   of k, with k a constant range within +AVT-STEP-BOUND+ that does not read C."
  (and (consp s)
       (case (car s)
         (:acc (%avt-small-range-p (%avt-eval (second s)) +avt-step-bound+))
         (:op (and (member (cadr s) '(+ -)) (= (length s) 4)
                   (let ((a (caddr s)) (b (cadddr s)))
                     (flet ((self-p (x) (and (consp x) (eq (car x) :cell) (eq (cdr x) c))))
                       (cond ((and (self-p a) (not (%avt-ir-mentions-cell-p b c)))
                              (%avt-small-range-p (%avt-eval b) +avt-step-bound+))
                             ((and (eq (cadr s) '+) (self-p b) (not (%avt-ir-mentions-cell-p a c)))
                              (%avt-small-range-p (%avt-eval a) +avt-step-bound+)))))))
         (t nil))))

(defun %avt-step-cell-p (c)
  "True when the solved cell C, given up, has exactly one init within +AVT-STEP-INIT-BOUND+ and every
   other source a step (%AVT-STEP-SOURCE-P), at least one."
  (and (not (svref c 1)) (svref c 3) (not (svref c 7))
       (let ((init nil) (steps 0))
         (dolist (s (svref c 2) (and init (plusp steps)))
           (cond ((%avt-step-source-p s c) (incf steps))
                 (init (return nil))
                 ((%avt-small-range-p (%avt-eval s) +avt-step-init-bound+) (setf init t))
                 (t (return nil)))))))

(defvar *avt-wide-step-vars* nil
  "NIL, or a one-element list whose car collects the variables %AVT-COLLECT-DECLARATIONS finds to be steps
   from an init that is only known to fit int64 (see %AVT-WIDE-STEP-CELL-P).")

(defvar *in-guard-split* nil
  "True while a LET rewritten by %GUARD-SPLIT-LET is being compiled: no second split inside it.")

(defun %avt-wide-step-cell-p (c)
  "Like %AVT-STEP-CELL-P, but the one init may be any expression."
  (and (not (svref c 1)) (svref c 3) (not (svref c 7))
       (let ((init nil) (steps 0))
         (dolist (s (svref c 2) (and init (plusp steps)))
           (cond ((%avt-step-source-p s c) (incf steps))
                 (init (return nil))
                 (t (setf init t)))))))

(defun %avt-collect-declarations (binding-info cells dead cands)
  "The declarations the solved CELLS of BINDING-INFO call for, and the new inits
   of the dead (NIL-init) ones: the two values of %ASSIGNED-BINDING-DECLARATIONS."
  (let ((decls '()) (inits '()))
    (loop for b in binding-info
          for c in cells
          for d in dead
          for v = (first b)
          for r = (and (member v cands)
                       (not (svref c 7))
                       (%avt-cell-value c))
          ;; Only where it pays: some read is raw, and the reads
          ;; that box the value (see the cell) are no more than
          ;; the assignments, which box it in a LispObject slot.
          do (when (and (null r) (not d) (member v cands)
                        ;; Every read of the variable is a raw one: a read that boxes it (an
                        ;; argument of a call) costs as much as the assignment it replaces, and
                        ;; the slot's checked steps are the extra.
                        (plusp (svref c 5))
                        (= (svref c 6) (svref c 5))
                        (%avt-step-cell-p c))
               (push `(type fixnum ,v) decls))
             (when (and (null r) (not d) (member v cands) (consp *avt-wide-step-vars*)
                        (plusp (svref c 5))
                        (<= (- (svref c 6) (svref c 5))
                            (1- (length (svref c 2))))
                        (not (%avt-step-cell-p c)) (%avt-wide-step-cell-p c))
               (push v (car *avt-wide-step-vars*)))
             (when (and (consp r)
                        (plusp (svref c 5))
                        (<= (- (svref c 6) (svref c 5))
                            (1- (length (svref c 2)))))
               (let ((decl (cond ((range-fits-int64-p r)
                                  `(type (integer ,(car r) ,(cdr r)) ,v))
                                 ((and (>= (car r) 0) (<= (cdr r) +u64-mask+)
                                       (not *emit-frame-locals*))
                                  `(type (unsigned-byte 64) ,v)))))
                 (when decl
                   (push decl decls)
                   (when d (push (cons v (car r)) inits))))))
    (values (nreverse decls) (nreverse inits))))

(defun %assigned-binding-declarations-sequential (binding-info body real-body mutated captured)
  "%ASSIGNED-BINDING-DECLARATIONS for a LET*: each init is walked with the
   earlier bindings in scope. Only for distinct names and non-NIL inits; a
   binding named twice would take the declaration of the other."
  (let ((names (mapcar (lambda (b) (var-name (first b))) binding-info)))
    (when (and (= (length names) (length (remove-duplicates names :test #'string=)))
               (every #'second binding-info))
      (let* ((dead (mapcar (constantly nil) binding-info))
             (cands (loop for b in binding-info
                          for v = (first b)
                          when (and (not (third b))
                                    (member (var-name v) mutated :test #'string=)
                                    (not (member (var-name v) captured :test #'string=))
                                    (not (%avt-var-declared-p v body)))
                            collect v)))
        (when cands
          (let ((*avt-cells* nil)
                (*avt-scope* nil)
                (*avt-go-watch* nil)
                (*avt-trips* 1)
                (*avt-counted-tagbody* nil)
                (*avt-budget* 200000)
                (cells '()))
            (catch '%avt-abort
              (multiple-value-bind (decl-types specials) (%avt-decls body)
                (labels ((enter (bs)
                           (if (null bs)
                               (%avt-shadow-specials
                                (remove-if (lambda (s) (member s binding-info :key #'first))
                                           specials)
                                real-body)
                               (let* ((b (car bs))
                                      (cell (car (%avt-bind-cells
                                                  (list (first b))
                                                  (list (%avt-form (second b)))
                                                  decl-types specials))))
                                 (when (third b) (setf (svref cell 3) t))
                                 (push cell cells)
                                 (%avt-with-binding ((first b) cell)
                                   (enter (cdr bs)))))))
                  (enter binding-info))
                (setf cells (nreverse cells))
                (when (and (%avt-solve *avt-cells*)
                           (loop for b in binding-info
                                 for c in cells
                                 thereis (and (member (first b) cands)
                                              (consp (%avt-eval (car (last (svref c 2))))))))
                  (%avt-collect-declarations binding-info cells dead cands))))))))))

(defun %avt-declared-names (decls)
  "The names the declarations %ASSIGNED-BINDING-DECLARATIONS made, (TYPE SPEC VAR)
   each. Their inits were walked with the assigned values, and are in the range."
  (loop for d in decls
        when (and (consp d) (eq (car d) 'type) (consp (cddr d)) (symbolp (caddr d)) (caddr d))
          collect (var-name (caddr d))))

(defun %assigned-binding-declarations (binding-info body real-body mutated captured
                                       sequential-p)
  "Type declarations for the variables of a parallel LET that its body assigns,
   or whose init is a wide (UNSIGNED-BYTE 64) (%U64-WIDE-INIT-P):
   (TYPE (INTEGER LO HI) VAR) or (TYPE (UNSIGNED-BYTE 64) VAR) when the init and
   every value assigned to VAR (see above) stay in that range, and the body reads
   VAR where a raw integer is used (%NATIVE-INT-USE-P). NIL when there is none.
   Not for a special, a variable a closure captures, or one with a declared type.
   A NIL init the body overwrites before reading it does not count; the second
   value is ((VAR . LO) ...) for such variables declared here, whose init is to
   be LO instead."
  (if sequential-p
      (%assigned-binding-declarations-sequential binding-info body real-body mutated captured)
    (let* ((dead (loop for b in binding-info
                       collect (and (null (second b)) (not (third b))
                                    (multiple-value-bind (found tags)
                                        (%nil-init-first-assignment (first b) real-body)
                                      (and found (list tags))))))
           (cands (loop for b in binding-info
                        for d in dead
                        for v = (first b)
                        when (and (not (third b)) (or (second b) d)
                                  (or (member (var-name v) mutated :test #'string=)
                                      (and (not d) (%u64-wide-init-p (second b))))
                                  (not (member (var-name v) captured :test #'string=))
                                  (not (%avt-var-declared-p v body)))
                          collect v)))
      (when cands
        (let ((*avt-cells* nil)
              (*avt-scope* nil)
              (*avt-go-watch* nil)
              (*avt-trips* 1)
              (*avt-counted-tagbody* nil)
              (*avt-budget* 200000))
          (catch '%avt-abort
            (let* ((inits (loop for b in binding-info
                                for d in dead
                                collect (cond (d '(:none))
                                              ((second b) (%avt-form (second b)))
                                              (t :top))))
                   (known (loop for b in binding-info
                                for i in inits
                                for d in dead
                                thereis (and (member (first b) cands)
                                             (or d (consp (%avt-eval i)))))))
              (when known
                (multiple-value-bind (decl-types specials) (%avt-decls body)
                  (let ((cells (%avt-bind-cells (mapcar #'first binding-info) inits
                                                decl-types specials)))
                    (loop for b in binding-info
                          for c in cells
                          for d in dead
                          when (third b) do (setf (svref c 3) t)
                          when d do (setf (svref c 7) (cons :pending (car d))))
                    (labels ((enter (bs cs)
                               (if (null bs)
                                   (%avt-shadow-specials
                                    (remove-if (lambda (s) (member s binding-info :key #'first))
                                               specials)
                                    real-body)
                                   (%avt-with-binding ((first (car bs)) (car cs))
                                     (enter (cdr bs) (cdr cs))))))
                      (enter binding-info cells))
                    (when (%avt-solve *avt-cells*)
                      (%avt-collect-declarations binding-info cells dead cands))))))))))))

(defun %dotnet-sym-p (x name)
  "True when X is a symbol named NAME in the DOTNET package. Cross-compile safe:
   on the SBCL host there is no DOTNET package, so this is simply always NIL and
   no .NET type inference happens during cross-compile."
  (and (symbolp x) (string= (symbol-name x) name)
       (let ((p (symbol-package x)))
         (and p (string= (package-name p) "DOTNET")))))

(defun %dotnet-init-type (init)
  "If the let/let* init form INIT statically denotes a typed .NET value, return
   its .NET type-name string, else NIL. Mirrors the receiver/arg type sources the
   DOTNET:INVOKE compiler macro already understands:
     (the (dotnet \"T\") E)  -> \"T\"   (E is asserted to be a .NET object of T)
     (dotnet:new \"T\" ...)   -> \"T\"
     (dotnet:box E \"T\")     -> \"T\"
   The variable bound to such an init holds a .NET object of T, so a later
   (dotnet:invoke var ...) can be lowered to a typed direct callvirt."
  (and (consp init)
       (let ((head (car init)))
         (cond
           ((and (symbolp head) (string= (symbol-name head) "THE")
                 (consp (cdr init)) (consp (cadr init)) (consp (cddr init)))
            (let ((spec (cadr init)))
              (and (symbolp (car spec)) (string= (symbol-name (car spec)) "DOTNET")
                   (consp (cdr spec)) (stringp (cadr spec))
                   (cadr spec))))
           ((%dotnet-sym-p head "NEW")
            (and (consp (cdr init)) (stringp (cadr init)) (cadr init)))
           ((%dotnet-sym-p head "BOX")
            (and (consp (cdr init)) (consp (cddr init)) (stringp (caddr init))
                 (caddr init)))
           (t nil)))))

(defun/pass infer-dotnet-typed-bindings "infer:dotnet-typed" (binding-info mutated outer)
  "Compute the .NET-typed-locals environment for a let/let* body. Start from OUTER
   (the enclosing environment), drop every name this let binds (so a rebinding
   shadows an outer typed local even when the new init is untyped), then add an
   entry for each non-special, non-mutated binding whose init denotes a typed .NET
   value. Each new entry is (name-string type-string . local-key); the key lets
   the consumer verify the binding is still the live one (see
   DOTNET-VALID-TYPED-LOCALS). Mutated bindings are excluded because a setf could
   replace the value with a different type, which would miscompile the direct
   callvirt."
  (let* ((bound-names (mapcar (lambda (b) (var-name (first b))) binding-info))
         (result (remove-if (lambda (e) (member (car e) bound-names :test #'string=))
                            outer)))
    (dolist (b binding-info)
      (let ((var (first b)) (init (second b)) (is-special (third b)) (key (fourth b)))
        (unless (or is-special
                    (member (var-name var) mutated :test #'string=))
          (let ((type (%dotnet-init-type init)))
            (when type
              (push (list* (var-name var) type key) result))))))
    result))

(defun extract-double-float-locals (body)
  "Parallel to extract-fixnum-locals for double-float."
  (let ((result '()))
    (dolist (form body)
      (unless (and (consp form) (eq (car form) 'declare))
        (return))
      (dolist (decl (cdr form))
        (when (consp decl)
          (cond
            ((eq (car decl) 'double-float)
             (dolist (v (cdr decl))
               (when (symbolp v) (pushnew (var-name v) result :test #'string=))))
            ((and (eq (car decl) 'type) (%double-float-type-spec-p (cadr decl)))
             (dolist (v (cddr decl))
               (when (symbolp v) (pushnew (var-name v) result :test #'string=))))))))
    result))

(defun decimal-type-name-p (sym)
  "T iff SYM is specifically DOTCL:DECIMAL, keyed on symbol-NAME *and* home
   PACKAGE-NAME. Both are cross-compile-safe strings (dotcl:decimal need not exist on
   the SBCL host, so EQ is unusable), yet the package check keeps a bare or foreign
   DECIMAL (CL-USER::DECIMAL, my-lib::DECIMAL) from being mistaken for the CLR decimal
   type and mis-triggering native decimal codegen. Under (use-package :dotcl) an
   unqualified DECIMAL resolves to dotcl:decimal and still matches."
  (and (symbolp sym)
       (string= (symbol-name sym) "DECIMAL")
       (let ((p (symbol-package sym)))
         (and p (string= (package-name p) "DOTCL")))))

(defun extract-decimal-locals (body)
  "Parallel to extract-double-float-locals for decimal. Only the
   (type decimal ...) / (decimal ...) forms; decimal is non-standard, so there is
   no bare shorthand class name to also accept beyond these."
  (let ((result '()))
    (dolist (form body)
      (unless (and (consp form) (eq (car form) 'declare))
        (return))
      (dolist (decl (cdr form))
        (when (consp decl)
          (cond
            ((decimal-type-name-p (car decl))
             (dolist (v (cdr decl))
               (when (symbolp v) (pushnew (var-name v) result :test #'string=))))
            ((and (symbolp (car decl)) (string= (symbol-name (car decl)) "TYPE")
                  (decimal-type-name-p (cadr decl)))
             (dolist (v (cddr decl))
               (when (symbolp v) (pushnew (var-name v) result :test #'string=))))))))
    result))

(defun extract-single-float-locals (body)
  "Parallel to extract-double-float-locals for single-float."
  (let ((result '()))
    (dolist (form body)
      (unless (and (consp form) (eq (car form) 'declare))
        (return))
      (dolist (decl (cdr form))
        (when (consp decl)
          (cond
            ((eq (car decl) 'single-float)
             (dolist (v (cdr decl))
               (when (symbolp v) (pushnew (var-name v) result :test #'string=))))
            ((and (eq (car decl) 'type) (%single-float-type-spec-p (cadr decl)))
             (dolist (v (cddr decl))
               (when (symbolp v) (pushnew (var-name v) result :test #'string=))))))))
    result))

(defun %tree-finds-sbit-p (form var &optional layout)
  "T when FORM's tree contains (SBIT VAR ...) or (BIT VAR ...): a bit read, or the place of a bit write."
  (declare (ignore layout))
  (cond ((and (consp form) (symbolp (car form))
              (member (symbol-name (car form)) '("SBIT" "BIT") :test #'string=)
              (consp (cdr form)) (symbolp (cadr form)) (cadr form)
              (string= (var-name (cadr form)) var))
         t)
        ((and (consp form) (eq (car form) 'quote)) nil)
        ((consp form) (or (%tree-finds-sbit-p (car form) var) (%tree-finds-sbit-p (cdr form) var)))
        (t nil)))

(defun %bit-vector-decl-p (spec)
  "SPEC names a rank-1 simple bit vector: SIMPLE-BIT-VECTOR, (SIMPLE-BIT-VECTOR [* | N]), (SIMPLE-ARRAY BIT (* | N))."
  (cond ((and (symbolp spec) spec (string= (symbol-name spec) "SIMPLE-BIT-VECTOR")) t)
        ((and (consp spec) (symbolp (car spec)) (string= (symbol-name (car spec)) "SIMPLE-BIT-VECTOR")
              (or (null (cdr spec)) (and (consp (cdr spec)) (null (cddr spec)))))
         t)
        ((and (consp spec) (symbolp (car spec)) (string= (symbol-name (car spec)) "SIMPLE-ARRAY")
              (consp (cdr spec)) (symbolp (cadr spec)) (cadr spec) (string= (symbol-name (cadr spec)) "BIT")
              (consp (cddr spec)) (null (cdddr spec))
              (consp (caddr spec)) (null (cdr (caddr spec))))
         t)
        (t nil)))

(defun extract-bit-backing-locals (body)
  "CSTATE-ARRAY-BACKING-LOCALS entries (NAME KEY BACK :BIT SIZE ...) for the variables the head declare forms of
   BODY declare a simple bit vector, that BODY reads or writes with SBIT / BIT inside a loop. Not a variable that
   is boxed or that BODY assigns (a SETQ installs another array). Must be called with *locals* bound."
  (let ((cands '()))
    (dolist (form body)
      (unless (and (consp form) (eq (car form) 'declare)) (return))
      (dolist (decl (cdr form))
        (when (consp decl)
          (let* ((typed (eq (car decl) 'type))
                 (spec (if typed (cadr decl) (car decl)))
                 (vars (if typed (cddr decl) (cdr decl))))
            (when (%bit-vector-decl-p spec)
              (dolist (v vars)
                (when (and (symbolp v) v (lookup-local v) (not (boxed-var-p v))
                           (%var-iterated-access-p body (var-name v) nil (function %tree-finds-sbit-p)))
                  (pushnew v cands :test #'eq))))))))
    (when cands
      (let ((mutated (find-mutated-and-captured-vars body (mapcar #'var-name cands))))
        (loop for v in cands
              unless (member (var-name v) mutated :test #'string=)
                collect (list (var-name v) (lookup-local v) (gen-local "BBACK") :bit (gen-local "BSIZE")
                              nil nil nil nil nil nil nil))))))

(defun %literal-bit-make-array-p (init)
  "INIT is (MAKE-ARRAY DIM :ELEMENT-TYPE 'BIT [:INITIAL-ELEMENT X]) with DIM an expression that is no list literal: a
   fresh bit vector, simple and one-dimensional when DIM is an integer (%LITERAL-BIT-MAKE-ARRAY-SURE-P)."
  (and (consp init) (symbolp (car init)) (string= (symbol-name (car init)) "MAKE-ARRAY")
       (not (local-function-entry (car init)))
       (consp (cdr init))
       (not (and (consp (cadr init)) (symbolp (car (cadr init)))
                 (member (symbol-name (car (cadr init))) '("QUOTE" "LIST" "VECTOR") :test #'string=)))
       (let ((keys (cddr init)) (et nil))
         (and (evenp (length keys))
              (loop for (k v) on keys by #'cddr
                    always (and (keywordp k)
                                (cond ((string= (symbol-name k) "ELEMENT-TYPE")
                                       (setq et (and (consp v) (eq (car v) 'quote) (consp (cdr v))
                                                     (symbolp (cadr v)) (cadr v)
                                                     (string= (symbol-name (cadr v)) "BIT")))
                                       t)
                                      ((string= (symbol-name k) "INITIAL-ELEMENT") t)
                                      (t nil))))
              et))))

(defun %literal-bit-make-array-sure-p (init)
  "INIT is a literal bit MAKE-ARRAY whose DIM is computed as an integer: the vector is simple and rank 1."
  (and (%literal-bit-make-array-p init) (fixnum-long-lowerable-p (cadr init))))

(defun %mark-made-bit-entries (entries binding-info)
  "ENTRIES, with the :NEVER-NULL mark on those of a binding whose init is the literal bit MAKE-ARRAY: the vector it
   holds is the fresh simple one, so the fetch cannot decline and an access needs no test for a missing buffer."
  (dolist (e entries entries)
    (let ((b (find (first e) binding-info :key (lambda (b) (var-name (first b))) :test #'string=)))
      (when (and b (not (third b)) (%literal-bit-make-array-sure-p (second b)))
        (setf (nth 9 e) :never-null)))))

(defun infer-bit-backing-bindings (binding-info mutated body)
  "Entries for the LET bindings whose init is a literal bit MAKE-ARRAY (%LITERAL-BIT-MAKE-ARRAY-P) and that BODY
   reads or writes with SBIT / BIT inside a loop; not a variable that is assigned or boxed."
  (loop for b in binding-info
        for var = (first b)
        when (and (symbolp var) var (not (third b))
                  (%literal-bit-make-array-p (second b))
                  (lookup-local var)
                  (eq (lookup-local var) (fourth b))
                  (not (boxed-var-p var))
                  (not (member (var-name var) mutated :test #'string=))
                  (%var-iterated-access-p body (var-name var) nil (function %tree-finds-sbit-p)))
          collect (list (var-name var) (lookup-local var) (gen-local "BBACK") :bit (gen-local "BSIZE")
                        nil nil nil nil nil (and (%literal-bit-make-array-sure-p (second b)) :never-null) nil)))

(defun extract-array-backing-locals (body)
  "Scan the head declare forms of BODY for variables declared
   (SIMPLE-ARRAY <integer or float type> (DIM)) of rank 1 (or a SIMPLE-STRING)
   and return
   *array-backing-locals* entries (NAME KEY BACKING-SYMBOL KIND NARROW) for those
   whose element buffer may be fetched once at binding time.

   A variable is excluded when it is boxed (a captured, assigned variable does
   not live in a plain slot) or when BODY assigns to it: a SETQ can install a
   different array, and the buffer was fetched from the first one. The
   assignment question is asked with the same walk the boxing decision uses, and
   only when some declaration qualifies, so a body with no such declaration pays
   nothing.

   Must be called with *locals* bound -- KEY is the variable's slot via
   lookup-local, which ARRAY-BACKING-ENTRY re-checks."
  (let ((cands '()))
    (dolist (form body)
      (unless (and (consp form) (eq (car form) 'declare)) (return))
      (dolist (decl (cdr form))
        (when (consp decl)
          ;; Both spellings: (TYPE SPEC V) and the bare (SPEC V), because CL
          ;; lets a declaration use a type name directly and (SIMPLE-STRING S)
          ;; is how a string parameter is actually written.
          (let* ((typed (eq (car decl) (quote type)))
                 (spec (if typed (cadr decl) (car decl)))
                 (vars (if typed (cddr decl) (cdr decl)))
                 (kind (or (%simple-array-backing-kind spec)
                           (%simple-string-backing-kind spec)))
                 (any-rank (and (not kind)
                                (let ((s (%array-spec-of-type spec)))
                                  (and s (eq (third s) '*) s)))))
            (when (or kind any-rank)
              (dolist (v vars)
                (when (and any-rank (symbolp v) v)
                  ;; No rank declared: the one the AREFs on V take, with a
                  ;; fetch that declines for an array of any other.
                  (let* ((names (cons (var-name v) (%let-aliases-of body (var-name v))))
                         (rank (%aref-rank-in body names)))
                    (setf spec (and rank (%array-spec-with-rank any-rank rank))
                          kind (and spec
                                    (lookup-local v) (not (boxed-var-p v))
                                    (some (lambda (name)
                                            (%var-iterated-access-p
                                             body name nil (function %tree-finds-aref-p)))
                                          names)
                                    (%simple-array-backing-kind spec)))))
                (when (and kind (symbolp v) (lookup-local v) (not (boxed-var-p v))
                           ;; The :CHAR fetch is gated on the variable being read
                           ;; from inside a loop; the integer kinds are not. The
                           ;; difference is that BackingChars never signals for a
                           ;; value that is not an array (and a non-simple one is
                           ;; caught by %CHECK-SIMPLE-DECL when this declines), so
                           ;; declining to hoist a string costs only speed --
                           ;; whereas declining to hoist an array would also drop
                           ;; the TYPE-ERROR a false (SIMPLE-ARRAY ...) declaration
                           ;; gets from the fetch, which two tests pin. The reason
                           ;; the array kinds are ungated is that diagnostic, and
                           ;; this kind has no diagnostic to lose.
                           ;;
                           ;; It matters because the prologue runs at every
                           ;; binding, loop or not: a parser that SUBSEQs a fresh
                           ;; string and reads it once was paying a fetch it could
                           ;; never amortise.
                           ;;
                           ;; The float kinds are gated the same way. Their
                           ;; fetch signals for a vector of another element
                           ;; type above (safety 0), but without it the
                           ;; per-element helper reads such a vector, so the
                           ;; gate costs no wrong answer.
                           (case kind
                             (:char (%var-iterated-access-p
                                     body (var-name v) nil
                                     (function %tree-finds-schar-p)))
                             ((:f64 :f32)
                              (some (lambda (name)
                                      (%var-iterated-access-p
                                       body name nil (function %tree-finds-aref-p)))
                                    (cons (var-name v)
                                          (%let-aliases-of body (var-name v)))))
                             (t t)))
                  (pushnew (list (var-name v) v kind
                                 (%simple-array-store-narrow spec)
                                 (and (not (eq kind :char))
                                      (%simple-array-backing-dims spec))
                                 (let ((ty (%expand-array-type spec)))
                                   (and (consp ty) (consp (cdr ty)) (cadr ty)))
                                 (and any-rank (if typed (cadr decl) (car decl))))
                           cands
                           :test (function string=) :key (function car)))))))))
    (when cands
      (let ((mutated (find-mutated-and-captured-vars body (mapcar #'car cands))))
        ;; :CHECKED: above (safety 0) an integer buffer's fetch also matches
        ;; the vector's element type against the declared one
        ;; (ARRAY-BACKING-PROLOGUE), so its elements are known to be in the
        ;; declared element type (%ELEMENT-STORE-RANGE). A float buffer's
        ;; fetch there signals instead of answering null (%BACKING-NEVER-DECLINES-P).
        (loop with checked = (not (compiling-at-safety-0-p))
              for (name sym kind narrow dims elt maybe) in cands
              unless (member name mutated :test #'string=)
                collect (list name (lookup-local sym) (gen-local "ABACK") kind
                              narrow
                              (cond (maybe :maybe)
                                    ((and checked (member kind '(1 2 3 4 :f64 :f32))) :checked))
                              (mapcar (lambda (d) (if (integerp d) d (gen-local "ADIM")))
                                      dims)
                              elt nil
                              ;; NIL, or :NEVER-NULL for a buffer whose fetch cannot answer
                              ;; null. For these kinds the fetch is the *Checked entry whatever
                              ;; the safety (ARRAY-BACKING-PROLOGUE emits it for a :NEVER-NULL
                              ;; entry): it returns the array or signals a TYPE-ERROR, for a
                              ;; non-simple array (a SIMPLE-ARRAY declaration says the value is
                              ;; not one) and for anything that is not the declared array. The
                              ;; check is made once, at the binding, so an access is the bare
                              ;; element load with no test for a missing buffer. Above (safety 0)
                              ;; that was already the fetch; at (safety 0) the plain fetch used
                              ;; to answer null for such a value and send every access to the
                              ;; per-element helper, which also kept a large function's every
                              ;; access behind a branch. The kinds whose entry can answer null
                              ;; for a foreign-width array (3, 4) and the :MAYBE entries
                              ;; (declining by design) keep the per-access test.
                              (and (not maybe) (member kind '(:u64 1 2)) :never-null)
                              nil
                              ;; The declaration the declining fetch does not
                              ;; diagnose, checked ahead of it.
                              (and maybe checked maybe)))))))

(defun %map-tree-symbols (fn tree)
  (cond ((%quote-form-p tree)
         (%quoted-data-find (lambda (a) (when (and a (symbolp a)) (funcall fn a)) nil) (cdr tree))
         nil)
        ((consp tree) (%map-tree-symbols fn (car tree)) (%map-tree-symbols fn (cdr tree)))
        ((and tree (symbolp tree)) (funcall fn tree))))

(defun %tree-mentions-any-p (tree names)
  (cond ((%quote-form-p tree)
         (%quoted-data-find (lambda (a) (and a (symbolp a) (member a names :test #'eq))) (cdr tree)))
        ((consp tree) (or (%tree-mentions-any-p (car tree) names)
                          (%tree-mentions-any-p (cdr tree) names)))
        (t (and tree (symbolp tree) (member tree names :test #'eq) t))))

(defun %local-macro-definitions (body)
  "The (NAME LAMBDA-LIST . BODY) definitions of the MACROLET macros in scope
   here and of those BODY binds with MACROLET."
  (let ((defs '()))
    (dolist (scope *macroexpand-scope*)
      (when (listp scope)
        (dolist (d scope)
          (when (and (consp d) (symbolp (car d)) (macrolet-shadowed-p (car d)))
            (push d defs)))))
    (labels ((walk (form)
               (when (and (consp form) (not (eq (car form) 'quote)))
                 (when (and (eq (car form) 'macrolet) (consp (cdr form)) (listp (cadr form)))
                   (dolist (d (cadr form))
                     (when (and (consp d) (symbolp (car d))) (push d defs))))
                 (do ((r form (cdr r)))
                     ((not (consp r)))
                   (walk (car r))))))
      (dolist (f body) (walk f)))
    defs))

(defun %macros-reaching (sym defs)
  "The names of the macros in DEFS whose definition mentions SYM, directly or
   through another such macro."
  (let ((names '()) (changed t))
    (loop while changed
          do (setf changed nil)
             (dolist (d defs)
               (unless (member (car d) names :test #'eq)
                 (when (or (%tree-mentions-any-p (cdr d) (list sym))
                           (and names (%tree-mentions-any-p (cdr d) names)))
                   (push (car d) names)
                   (setf changed t)))))
    names))

(defun %constant-read-sites (body sym macros)
  "The number of (AREF SYM ...) forms and calls to MACROS in BODY's tree."
  (let ((n 0))
    (labels ((walk (form)
               (when (and (consp form) (not (eq (car form) 'quote)))
                 (when (or (and (eq (car form) 'aref) (consp (cdr form)) (eq (cadr form) sym))
                           (and (symbolp (car form)) (member (car form) macros :test #'eq)))
                   (incf n))
                 (do ((r form (cdr r)))
                     ((not (consp r)))
                   (walk (car r))))))
      (dolist (f body) (walk f)))
    n))

(defun extract-constant-array-backing-locals (body)
  "*array-backing-locals* entries for the constant variables BODY reads as
   (AREF C I) inside a loop, whose value is a rank-1 simple array with an
   unboxed buffer: the buffer is fetched once in the prologue instead of each
   element going through the helper. The kind is the value's own element type.
   The entry's KEY is NIL (a constant has no slot; LOOKUP-LOCAL answers NIL
   for it) and its last element is the symbol, which the prologue loads."
  (let ((syms '()))
    (labels ((walk (form)
               (when (and (consp form) (not (eq (car form) 'quote)))
                 (when (and (eq (car form) 'aref)
                            (consp (cdr form))
                            (symbolp (cadr form))
                            (cadr form)
                            (not (member (cadr form) syms :test #'eq))
                            (constant-array-numeric-info (cadr form)))
                   (push (cadr form) syms))
                 (do ((r form (cdr r)))
                     ((not (consp r)))
                   (walk (car r))))))
      (dolist (f body) (walk f)))
    (let ((defs (%local-macro-definitions body)))
      (dolist (d defs)
        (%map-tree-symbols (lambda (s)
                             (when (and (not (member s syms :test #'eq))
                                        (constant-array-numeric-info s))
                               (push s syms)))
                           (cdr d)))
      (when (and syms (not (local-function-entry 'aref)))
        (loop for c in syms
              for val = (symbol-value c)
              for dims = (array-dimensions val)
              for spec = `(simple-array ,(array-element-type val) ,dims)
              for kind = (%simple-array-backing-kind spec)
              for reaching = (%macros-reaching c defs)
              when (and kind (not (eq kind :char))
                        (or (%var-iterated-access-p
                             body (var-name c) nil
                             (lambda (form var layout)
                               (or (%tree-finds-aref-p form var layout)
                                   (and reaching (%tree-mentions-any-p form reaching)))))
                            ;; Read often enough without a loop: a round written
                            ;; out in full.
                            (>= (%constant-read-sites body c reaching) 4)))
                collect (list (var-name c) nil (gen-local "ABACK") kind
                              (%simple-array-store-narrow spec) nil
                              (and (cdr dims) dims)
                              (array-element-type val) c :never-null))))))

(defun %collected-constant-backing (c)
  "The entry for the constant array C in *CONSTANT-BACKING-COLLECTOR*, made on
   the first read. Its fetch signals instead of declining (the tenth element),
   so every access is the bare element load."
  (let ((cell *constant-backing-collector*))
    (and cell
         (not (local-function-entry 'aref))
         (constant-array-numeric-info c)
         (or (find c (car cell) :key #'ninth :test #'eq)
             (and (not (member c (cdr cell) :test #'eq))
                  (let* ((val (symbol-value c))
                         (dims (array-dimensions val))
                         (spec `(simple-array ,(array-element-type val) ,dims))
                         (kind (%simple-array-backing-kind spec)))
                    (when (and kind (not (eq kind :char)))
                      (let ((e (list (var-name c) nil (gen-local "ABACK") kind
                                     (%simple-array-store-narrow spec) nil
                                     (and (cdr dims) dims)
                                     (array-element-type val) c :never-null
                                     (gen-local "ACONST"))))
                        (push e (car cell))
                        e))))))))

(defun %written-constant-arrays (body)
  "The constant arrays named in BODY or in the MACROLET definitions in scope.
   EXTRACT-CONSTANT-ARRAY-BACKING-LOCALS has decided about these; the DEFUN
   collects only the ones that reach the body from elsewhere."
  (let ((syms '()) (budget 200000))
    (labels ((walk (form)
               (loop while (and (consp form) (plusp (decf budget))
                                (not (eq (car form) 'quote)))
                     do (walk (car form))
                        (setf form (cdr form)))
               (when (and form (symbolp form)
                          (not (member form syms :test #'eq))
                          (constant-array-numeric-info form))
                 (push form syms))))
      (walk body)
      (dolist (d (%local-macro-definitions body))
        (walk (cdr d))))
    syms))

(defun array-backing-entry-for-read (expr)
  "ARRAY-BACKING-ENTRY, or for (AREF C IDX...) on a constant array that has no
   entry, the one the enclosing DEFUN collects."
  (or (array-backing-entry expr)
      (and *constant-backing-collector*
           (consp expr) (eq (car expr) 'aref)
           (consp (cdr expr)) (symbolp (cadr expr)) (cadr expr)
           (let ((e (%collected-constant-backing (cadr expr))))
             (and e
                  (= (length (cddr expr)) (max 1 (length (backing-entry-dims e))))
                  (let ((n (if (backing-entry-dims e) nil
                               (length (symbol-value (cadr expr))))))
                    (loop for idx in (cddr expr)
                          for d in (or (backing-entry-dims e) (list n))
                          for k = (%const-index-value idx)
                          never (and k (or (minusp k) (>= k d)))))
                  e)))))

(defun %make-array-typed-element-name (spec)
  "The runtime's element type name (LispVector.ElementTypeName) for the constant
   element type SPEC, when it is one whose name does not depend on a DEFTYPE and
   that has storage of its own: (UNSIGNED-BYTE N) and (SIGNED-BYTE N) for N from
   1 to 64, FIXNUM, BIT, the float and the character types. Else NIL. Mirrors
   Runtime.ParseElementTypeName for these."
  (cond ((and (consp spec) (member (car spec) '(unsigned-byte signed-byte))
              (consp (cdr spec)) (null (cddr spec))
              (integerp (cadr spec)) (<= 1 (cadr spec) 64))
         (let* ((n (cadr spec))
                (unsigned (eq (car spec) 'unsigned-byte))
                (w (find-if (lambda (w) (<= n w))
                            (if unsigned '(1 2 4 7 8 15 16 31 32 62 63 64) '(8 16 32 63 64)))))
           (cond ((and unsigned (= w 1)) "BIT")
                 ((and (not unsigned) (= w 63)) "FIXNUM")
                 (t (format nil "~A-~D" (symbol-name (car spec)) w)))))
        ((eq spec 'fixnum) "FIXNUM")
        ((eq spec 'standard-char) "BASE-CHAR")
        ((member spec '(bit character base-char single-float double-float))
         (symbol-name spec))
        ((eq spec 'short-float) "SINGLE-FLOAT")
        ((eq spec 'long-float) "DOUBLE-FLOAT")
        (t nil)))

(defun %integer-range-as-byte-spec (spec)
  "SPEC, or for (INTEGER LO HI) with both bounds integers the (UNSIGNED-BYTE N) /
   (SIGNED-BYTE N) it upgrades to (the form DOTCL:TYPEXPAND gives (UNSIGNED-BYTE 64))."
  (if (and (consp spec) (eq (car spec) 'integer) (consp (cdr spec)) (consp (cddr spec))
           (null (cdddr spec)) (integerp (cadr spec)) (integerp (caddr spec))
           (<= (cadr spec) (caddr spec)))
      (let ((lo (cadr spec)) (hi (caddr spec)))
        (if (>= lo 0)
            `(unsigned-byte ,(max 1 (integer-length hi)))
            `(signed-byte ,(1+ (max (integer-length lo) (integer-length hi))))))
      spec))

(defun compile-make-array (args)
  "(MAKE-ARRAY DIMS :ELEMENT-TYPE 'SPEC [:INITIAL-ELEMENT X]) with SPEC, or the
   expansion of the DEFTYPE SPEC names, one %MAKE-ARRAY-TYPED-ELEMENT-NAME names,
   the keywords in either order:
   Runtime.MakeArrayOfType[Init] with the name resolved here, instead of the
   generic function, which looks up MAKE-ARRAY, builds an argument array and
   parses the element type on every call. Anything else is the generic call."
  (let* ((keys (cdr args))
         (plist (and (member (length keys) '(2 4))
                     (loop for (k) on keys by #'cddr
                           always (and (keywordp k)
                                       (member (symbol-name k) '("ELEMENT-TYPE" "INITIAL-ELEMENT")
                                               :test #'string=)))
                     (loop for (k v) on keys by #'cddr
                           collect (cons (symbol-name k) v))))
         (spec-form (cdr (assoc "ELEMENT-TYPE" plist :test #'string=)))
         (init (assoc "INITIAL-ELEMENT" plist :test #'string=))
         (name (and plist
                    (= (length plist)
                       (length (remove-duplicates plist :key #'car :test #'string=)))
                    (consp spec-form) (eq (car spec-form) 'quote) (consp (cdr spec-form))
                    (null (cddr spec-form))
                    (or (%make-array-typed-element-name (cadr spec-form))
                        ;; A DEFTYPE known here stands for its expansion (CLHS 3.2.2.3).
                        (and (symbolp (cadr spec-form)) (cadr spec-form)
                             (not (eq (symbol-package (cadr spec-form))
                                      (find-package "COMMON-LISP")))
                             (%make-array-typed-element-name
                              (%integer-range-as-byte-spec
                               (%typexpand-for-range (cadr spec-form)))))))))
    (cond ;; (MAKE-ARRAY n): the direct entry, with no function lookup and no
          ;; argument array. A dimension list or a bad dimension is the shared body.
          ((and (consp args) (null keys) (not (local-function-entry 'make-array)))
           `(,@(compile-value-args (list (first args)))
             (:call "Runtime.MakeArray1")))
          ;; (MAKE-ARRAY n :INITIAL-ELEMENT x): the same, with the one keyword the
          ;; common call has.
          ((and (consp args) (= (length keys) 2)
                (eq (first keys) :initial-element)
                (not (local-function-entry 'make-array)))
           `(,@(compile-value-args (list (first args) (second keys)))
             (:call "Runtime.MakeArrayInit")))
          ((and (not name) plist
                (= (length plist)
                   (length (remove-duplicates plist :key #'car :test #'string=)))
                (consp spec-form) (eq (car spec-form) 'array-element-type)
                (consp (cdr spec-form)) (null (cddr spec-form))
                (not (local-function-entry 'array-element-type))
                (or (null init)
                    (string= (symbol-name (first keys)) "ELEMENT-TYPE")))
           (if init
               `(,@(compile-value-args (list (first args) (cadr spec-form) (cdr init)))
                 (:call "Runtime.MakeArrayLikeInit"))
               `(,@(compile-value-args (list (first args) (cadr spec-form)))
                 (:call "Runtime.MakeArrayLike"))))
          ((and name init)
           `(,@(compile-value-args (list (first args) spec-form (cdr init)))
             (:ldstr ,name)
             (:call "Runtime.MakeArrayOfTypeInit")))
          (name
           `(,@(compile-value-args (list (first args) spec-form))
             (:ldstr ,name)
             (:call "Runtime.MakeArrayOfType")))
          ((%make-array-literal-keys-p keys)
           (%compile-make-array-keys args))
          (t (compile-named-call 'make-array args)))))

(defparameter +make-array-key-bits+
  '(("INITIAL-ELEMENT" . 1) ("INITIAL-CONTENTS" . 2) ("ELEMENT-TYPE" . 4) ("ADJUSTABLE" . 8)
    ("FILL-POINTER" . 16) ("DISPLACED-TO" . 32) ("DISPLACED-INDEX-OFFSET" . 64))
  "The keywords of MAKE-ARRAY the literal-keyword entry takes, with their bit in the
   mask Runtime.MakeArrayKw reads.")

(defun %make-array-literal-keys-p (keys)
  "True when KEYS is a plist of at least one literal MAKE-ARRAY keyword, each at most once.
   :ALLOW-OTHER-KEYS, a key that is not a literal, a repeated key and an odd list are the
   generic call."
  (and keys
       (evenp (length keys))
       (not (local-function-entry 'make-array))
       (let ((names (loop for (k) on keys by #'cddr
                          collect (and (keywordp k) (symbol-name k)))))
         (and (every (lambda (n) (and n (assoc n +make-array-key-bits+ :test #'string=))) names)
              (= (length names) (length (remove-duplicates names :test #'string=)))))))

(defun %compile-make-array-keys (args)
  "(MAKE-ARRAY DIMS :KEY value ...) with literal keywords: Runtime.MakeArrayKw, the values
   in fixed positions and the keywords written as a mask, with no argument array. The
   forms are evaluated in the order written."
  (let* ((keys (cdr args))
         (names (loop for (k) on keys by #'cddr collect (symbol-name k)))
         (forms (cons (first args) (loop for (nil v) on keys by #'cddr collect v)))
         (temps (loop repeat (length forms) collect (gen-local "MKA")))
         (by-name (loop for n in names
                        for tmp in (cdr temps)
                        collect (cons n tmp)))
         (mask (loop for n in names sum (cdr (assoc n +make-array-key-bits+ :test #'string=))))
         ;; The keywords in the order written, 3 bits each: the index of the keyword's bit.
         (order (loop for n in names
                      for i from 0
                      sum (ash (1- (integer-length (cdr (assoc n +make-array-key-bits+ :test #'string=))))
                               (* 3 i)))))
    (flet ((arg (name)
             (let ((tmp (cdr (assoc name by-name :test #'string=))))
               (if tmp
                   `((:ldloc ,tmp))
                   (let ((*in-tail-position* nil) (*in-mv-context* nil))
                     (compile-expr nil))))))
      `(,@(loop for a in forms
                for tmp in temps
                append `((:declare-local ,tmp "LispObject")
                         ,@(let ((*in-tail-position* nil) (*in-mv-context* nil))
                             (compile-expr a))
                         (:stloc ,tmp)))
        (:ldloc ,(first temps))
        (:ldc-i4 ,mask)
        (:ldc-i4 ,order)
        ,@(arg "ELEMENT-TYPE")
        ,@(arg "INITIAL-ELEMENT")
        ,@(arg "INITIAL-CONTENTS")
        ,@(arg "ADJUSTABLE")
        ,@(arg "FILL-POINTER")
        ,@(arg "DISPLACED-TO")
        ,@(arg "DISPLACED-INDEX-OFFSET")
        (:call "Runtime.MakeArrayKw")))))

(defvar *replace-subseq-rewrite-off* nil)

(defun %replace-subseq-expansion (args)
  "(REPLACE a (SUBSEQ b s [e]) [:START1 .. :END1 ..]) as a form that, when A and B are distinct
   simple arrays, copies from B in place (:START2 / :END2) instead of through a copy of the
   subseq (a jonathan string with an escape copied the rest of the whole document every time).
   Distinct simple arrays cannot share storage, so the result is the same; anything else takes
   the original call. NIL when ARGS is not that shape."
  (let ((src (let ((s (and (consp (cdr args)) (second args))))
                (if (and (consp s) (eq (car s) (quote the)) (consp (cdr s)) (consp (cddr s)) (null (cdddr s)))
                    (caddr s)
                    s))))
    (when (and (not *cross-compiling*) (not *replace-subseq-rewrite-off*)
               (not (local-function-entry 'subseq)) (not (local-function-entry 'replace))
               (consp src) (eq (car src) 'subseq) (member (length (cdr src)) '(2 3))
               (let ((keys (cddr args)))
                 (and (evenp (length keys))
                      (every (lambda (k) (member k '(:start1 :end1))) (loop for (k) on keys by #'cddr collect k))
                      (= (length (loop for (k) on keys by #'cddr collect k))
                         (length (remove-duplicates (loop for (k) on keys by #'cddr collect k))))
                      ;; the bounds are evaluated before the source is copied here, after it in the
                      ;; call as written: only forms that cannot tell
                      (every #'%incf-pure-delta-p (loop for (nil v) on keys by #'cddr collect v)))))
      (let* ((a (gensym "RA")) (b (gensym "RB")) (s (gensym "RS")) (e (gensym "RE"))
             (keys (cddr args))
             (vals (loop for nil in (loop for (k) on keys by #'cddr collect k) collect (gensym "RV")))
             (names (loop for (k) on keys by #'cddr collect k)))
        `(let* ((,a ,(first args)) (,b ,(second src)) (,s ,(third src)) (,e ,(fourth src))
                ,@(loop for (nil v) on keys by #'cddr for g in vals collect `(,g ,v)))
           (if (and (not (eq ,a ,b)) (typep ,a 'simple-array) (typep ,b 'simple-array))
               (replace ,a ,b ,@(loop for n in names for g in vals append (list n g))
                        :start2 ,s :end2 ,e)
               (replace ,a (subseq ,b ,s ,e)
                        ,@(loop for n in names for g in vals append (list n g)))))))))

(defun compile-replace (args)
  "(REPLACE TARGET SOURCE &key START1 END1 START2 END2) with literal keywords, each
   at most once: Runtime.ReplaceKeys with the bounds in fixed positions (an absent
   start as 0, an absent end as NIL). The generic call looks up REPLACE and puts
   the arguments in an array, and reads the keywords out of it, on every call.
   The arguments are evaluated in the order written. Anything else (a keyword
   that is not a literal, :ALLOW-OTHER-KEYS, a repeated keyword, too few
   arguments) is the generic call."
  (let* ((keys (cddr args))
         (names (loop for (k) on keys by #'cddr collect k))
         (raw-copy (%raw-array-replace-form args))
         (sub-copy (and (not raw-copy) (%replace-subseq-expansion args))))
    (if sub-copy
        (let ((*replace-subseq-rewrite-off* t)) (compile-expr sub-copy))
    (if raw-copy
        (compile-expr raw-copy)
    (if (and (>= (length args) 2)
             (evenp (length keys))
             (every (lambda (k) (and (keywordp k) (member (symbol-name k) '("START1" "END1" "START2" "END2") :test #'string=)))
                    names)
             (= (length names) (length (remove-duplicates names)))
             (every (lambda (v) (fixnum-long-lowerable-p v)) (loop for (nil v) on keys by #'cddr collect v)))
        ;; The bounds, each lowered to a raw int64: ReplaceBoundsL takes them unboxed (an absent end is
        ;; the sentinel long.MinValue).
        ;; The forms are evaluated in the order written.
        (let* ((target (gen-local "RPT")) (source (gen-local "RPS"))
               (key-temps (loop for k in names collect (cons (symbol-name k) (gen-local "RPK")))))
          `((:declare-local ,target "LispObject")
            ,@(let ((*in-tail-position* nil) (*in-mv-context* nil)) (compile-expr (first args)))
            (:stloc ,target)
            (:declare-local ,source "LispObject")
            ,@(let ((*in-tail-position* nil) (*in-mv-context* nil)) (compile-expr (second args)))
            (:stloc ,source)
            ,@(loop for (nil v) on keys by #'cddr
                    for kt in key-temps
                    append `((:declare-local ,(cdr kt) "Int64")
                             ,@(let ((*in-tail-position* nil) (*in-mv-context* nil)) (compile-expr-to-long v))
                             (:stloc ,(cdr kt))))
            (:ldloc ,target) (:ldloc ,source)
            ,@(let ((k (cdr (assoc "START1" key-temps :test #'string=)))) (if k `((:ldloc ,k)) '((:ldc-i8 0))))
            ,@(let ((k (cdr (assoc "END1" key-temps :test #'string=)))) (if k `((:ldloc ,k)) '((:ldc-i8 -9223372036854775808))))
            ,@(let ((k (cdr (assoc "START2" key-temps :test #'string=)))) (if k `((:ldloc ,k)) '((:ldc-i8 0))))
            ,@(let ((k (cdr (assoc "END2" key-temps :test #'string=)))) (if k `((:ldloc ,k)) '((:ldc-i8 -9223372036854775808))))
            (:call "Runtime.ReplaceBoundsL")))
    (if (and (>= (length args) 2)
             (evenp (length keys))
             (every (lambda (k)
                      (and (keywordp k)
                           (member (symbol-name k) '("START1" "END1" "START2" "END2")
                                   :test #'string=)))
                    names)
             (= (length names) (length (remove-duplicates names))))
        ;; The value forms in the order written: TARGET, SOURCE, then the
        ;; value of each keyword (the keywords themselves are constants).
        (let* ((forms (list* (first args) (second args)
                             (loop for (nil v) on keys by #'cddr collect v)))
               (temps (loop repeat (length forms) collect (gen-local "RPL")))
               (by-name (loop for k in names
                              for tmp in (cddr temps)
                              collect (cons (symbol-name k) tmp))))
          (flet ((arg (name default)
                   (let ((tmp (cdr (assoc name by-name :test #'string=))))
                     (if tmp
                         `((:ldloc ,tmp))
                         (let ((*in-tail-position* nil) (*in-mv-context* nil))
                           (compile-expr default))))))
            `(,@(loop for a in forms
                      for tmp in temps
                      append `((:declare-local ,tmp "LispObject")
                               ,@(let ((*in-tail-position* nil) (*in-mv-context* nil))
                                   (compile-expr a))
                               (:stloc ,tmp)))
              (:ldloc ,(first temps))
              (:ldloc ,(second temps))
              ,@(arg "START1" 0)
              ,@(arg "END1" nil)
              ,@(arg "START2" 0)
              ,@(arg "END2" nil)
              (:call "Runtime.ReplaceKeys"))))
        (compile-named-call 'replace args)))))))

(defun %raw-array-replace-form (args)
  "For (REPLACE A B) where A and B are different variables with element buffers
   of the same kind, one of them a *RAW-ARRAY-PLAN* array, the copy as an
   element loop, so the raw array is not passed to a function."
  (when (= (length args) 2)
    (destructuring-bind (dst src) args
      (let ((de (array-backing-entry (list 'aref dst 0)))
            (se (array-backing-entry (list 'aref src 0))))
        (when (and de se
                   (not (string= (var-name dst) (var-name src)))
                   (or (%raw-array-entry-p de) (%raw-array-entry-p se))
                   (eql (fourth de) (fourth se))
                   (not (eq (fourth de) :char)))
          (let ((i (gensym "I")))
            (flet ((len (v e)
                     (if (%raw-array-entry-p e)
                         (fourth (find (third e) *raw-array-plan* :key #'second))
                         `(length ,v))))
              (let ((dl (len dst de)) (sl (len src se)))
                `(progn
                   (dotimes (,i ,(if (and (integerp dl) (integerp sl))
                                     (min dl sl)
                                     `(min ,dl ,sl)))
                     (setf (aref ,dst ,i) (aref ,src ,i)))
                   ,dst)))))))))

(defun %make-string-init-p (init)
  "True for (MAKE-STRING N [:INITIAL-ELEMENT C] [:ELEMENT-TYPE 'T]) whose result is a simple
   string of CHARACTER: no element type, or a quoted one that names CHARACTER (a DEFTYPE alias
   included). BASE-CHAR strings are another representation and give NIL."
  (and (consp init) (eq (car init) 'make-string)
       (not (local-function-entry 'make-string))
       (consp (cdr init))
       (do ((tail (cddr init) (cddr tail)))
           ((null tail) t)
         (let ((k (car tail)))
           (unless (and (symbolp k) k (consp (cdr tail))) (return nil))
           (cond ((string= (symbol-name k) "INITIAL-ELEMENT"))
                 ((string= (symbol-name k) "ELEMENT-TYPE")
                  (let ((f (cadr tail)))
                    (unless (and (consp f) (eq (car f) 'quote) (consp (cdr f)) (symbolp (cadr f))
                                 (eq (%typexpand-for-range (cadr f)) 'character))
                      (return nil))))
                 (t (return nil)))))))

(defun %make-array-simple-spec (init &optional elt-of)
  "If INIT is (MAKE-ARRAY DIMS ...) whose result is a rank-1 simple array with a
   constant element type, the type it would be declared as -- (SIMPLE-ARRAY ELT
   (N)) for a literal size N, (SIMPLE-ARRAY ELT (*)) otherwise; else NIL.

   Only the keywords that cannot make the result non-simple are accepted
   (:ELEMENT-TYPE, :INITIAL-ELEMENT, :INITIAL-CONTENTS). :ADJUSTABLE,
   :FILL-POINTER and :DISPLACED-TO -- and any keyword this does not know -- give
   NIL, whatever their value, since a value form is not inspected.

   ELT-OF, when given, maps the V of an :ELEMENT-TYPE (ARRAY-ELEMENT-TYPE V) to
   the element type V's array is known to have, or NIL."
  (and (consp init)
       (eq (car init) 'make-array)
       (not (local-function-entry 'make-array))
       (consp (cdr init))
       (member (%make-array-static-rank (cadr init)) '(1 2 3))
       (let ((spec nil) (seen nil))
         (do ((tail (cddr init) (cddr tail)))
             ((null tail)
              (and seen
                   (let ((dims (let ((d (cadr init)))
                                 (cond ((integerp d) (list d))
                                       ((and (consp d) (eq (car d) 'quote)
                                             (integerp (cadr d)))
                                        (list (cadr d)))
                                       ;; (LIST a b ..) / '(a b ..): each
                                       ;; dimension a literal or unknown.
                                       ((and (consp d) (eq (car d) 'list))
                                        (mapcar (lambda (x) (if (integerp x) x '*))
                                                (cdr d)))
                                       ((and (consp d) (eq (car d) 'quote)
                                             (consp (cadr d)))
                                        (copy-list (cadr d)))
                                       (t (list '*))))))
                     (list 'simple-array spec dims))))
           (let ((k (car tail)))
             (unless (and (symbolp k) (consp (cdr tail)))
               (return nil))
             (cond
               ((string= (symbol-name k) "ELEMENT-TYPE")
                (let ((f (cadr tail)))
                  (when seen (return nil))
                  (cond ((and (consp f) (eq (car f) 'quote) (consp (cdr f)))
                         (setf spec (cadr f) seen t))
                        ((and elt-of (consp f) (eq (car f) 'array-element-type)
                              (consp (cdr f)) (null (cddr f))
                              (not (local-function-entry 'array-element-type))
                              (funcall elt-of (cadr f)))
                         (setf spec (funcall elt-of (cadr f)) seen t))
                        (t (return nil)))))
               ((member (symbol-name k) '("INITIAL-ELEMENT" "INITIAL-CONTENTS")
                        :test #'string=))
               (t (return nil))))))))

;;; A function whose every result is a global variable proclaimed to hold the same SIMPLE-ARRAY
;;; type (a table picked by ETYPECASE, say) answers that type to the calls compiled later in the
;;; same compilation unit.

(defun %array-return-leaves (form fname)
  "The forms FORM can return, looking through PROGN, IF, COND, CASE / ECASE / CCASE,
   TYPECASE / ETYPECASE / CTYPECASE and THE; :UNKNOWN for a form it cannot
   see through or one that leaves by RETURN-FROM FNAME."
  (cond ((and (symbolp form) form (not (eq form t)) (not (keywordp form))) (list form))
        ((not (consp form)) (list :unknown))
        ((not (symbolp (car form))) (list :unknown))
        ((or (local-function-entry (car form)) (macrolet-shadowed-p (car form))) (list :unknown))
        (t
         (case (car form)
           (progn (if (cdr form) (%array-return-leaves (car (last form)) fname) (list :unknown)))
           (the (if (and (consp (cdr form)) (consp (cddr form)))
                    (%array-return-leaves (caddr form) fname)
                    (list :unknown)))
           (if (if (and (consp (cdr form)) (consp (cddr form)))
                   (append (%array-return-leaves (caddr form) fname)
                           (if (cdddr form) (%array-return-leaves (cadddr form) fname) (list :unknown)))
                   (list :unknown)))
           ((etypecase typecase ecase case ctypecase ccase)
            (if (and (consp (cdr form)) (listp (cddr form)))
                (loop for clause in (cddr form)
                      append (if (and (consp clause) (consp (cdr clause)))
                                 (%array-return-leaves (car (last clause)) fname)
                                 (list :unknown)))
                (list :unknown)))
           (t (list :unknown))))))

(defun %infer-array-return-type (name params body)
  "The SIMPLE-ARRAY type every result of the DEFUN body BODY of NAME has, when each is a global
   proclaimed to that same type; else NIL."
  (let* ((last-form (car (last body))))
    (when (and last-form
               (listp params)
               (not (and (consp last-form) (eq (car last-form) 'declare)))
               (not (%may-exit-block-p (if (consp name) (cadr name) name) body))
               (boundp '*proclaimed-variable-types*))
      (let ((leaves (%array-return-leaves last-form name))
            (type nil))
        (dolist (leaf leaves)
          (let ((ty (and (symbolp leaf)
                         (not (eq leaf :unknown))
                         ;; A parameter of that name is a different variable.
                         (not (member (var-name leaf) (extract-param-names params) :test #'string=))
                         (not (nth-value 1 (lookup-symbol-macro leaf)))
                         (gethash leaf *proclaimed-variable-types*))))
            (unless (and ty (consp ty) (%simple-array-decl-spec-p ty)
                         (or (null type) (equal type ty)))
              (return-from %infer-array-return-type nil))
            (setq type ty)))
        type))))

(defun %record-inferred-array-return-type (name params body)
  "Record, or forget, the inferred array return type of the DEFUN of NAME being compiled."
  (let ((ty (and (not *cross-compiling*)
                 (not (nth-value 1 (gethash name *function-return-types*)))
                 (%infer-array-return-type name params body))))
    (if ty
        (setf (gethash name *inferred-array-return-types*) (cons (%return-type-unit) ty))
        (remhash name *inferred-array-return-types*))))

(defun %inferred-array-return-type (name)
  "The array type a call of the global function NAME answers in the unit being compiled, or NIL."
  (multiple-value-bind (entry found) (gethash name *inferred-array-return-types*)
    (and found
         (%in-return-type-unit-p (car entry))
         (not (member name *notinline-functions*))
         (not (%global-notinline-p name))
         (cdr entry))))

(defun %declared-init-array-spec (init)
  "The SIMPLE-ARRAY type a LET init form is declared to produce: a global symbol
   with a proclaimed type, (THE T X), or (ACCESSOR OBJ) for a structure slot declared with one.
   NIL when the init is anything else or the declared type is not a SIMPLE-* array."
  (let ((ty (cond ((and (symbolp init) init (not (eq init t)) (not (keywordp init))
                        (boundp '*proclaimed-variable-types*)
                        (not (lookup-local init)))
                   (gethash init *proclaimed-variable-types*))
                  ((and (consp init) (= (length init) 2) (symbolp (car init))
                        (not (local-function-entry (car init)))
                        (boundp '*struct-accessor-types*)
                        (nth-value 1 (gethash (car init) *struct-accessor-types*)))
                   (gethash (car init) *struct-accessor-types*))
                  ;; (THE T X): the value is asserted to be of type T, which stays checked
                  ;; where the init is evaluated, so the variable holds a T for as long as
                  ;; it is not assigned (the callers take only unassigned bindings).
                  ((and (consp init) (eq (car init) 'the) (= (length init) 3)
                        (not (local-function-entry 'the))
                        (not (macrolet-shadowed-p 'the)))
                   (cadr init))
                  ;; A call of a global function with a declaimed FTYPE whose value is
                  ;; one array type (not an inferred type: those are for numbers).
                  ((and (consp init) (symbolp (car init)) (car init)
                        (not (local-function-entry (car init)))
                        (not (macro-function (car init)))
                        (nth-value 1 (gethash (car init) *function-return-types*))
                        (not (nth-value 1 (gethash (car init) *inferred-return-type-names*))))
                   (%single-value-type (gethash (car init) *function-return-types*)))
                  ;; A call of a function of this unit whose results are all one declaimed array.
                  ((and (consp init) (symbolp (car init)) (car init)
                        (not (local-function-entry (car init)))
                        (not (macrolet-shadowed-p (car init)))
                        (not (macro-function (car init))))
                   (%inferred-array-return-type (car init))))))
    ;; A DEFTYPE name stands for its expansion: a slot declared (:TYPE SIMPLE-OCTET-VECTOR) holds a
    ;; (SIMPLE-ARRAY (UNSIGNED-BYTE 8) (*)) exactly as one written out does.
    (let ((ty (and ty (%expand-array-type ty))))
      (and ty (consp ty) (%simple-array-decl-spec-p ty) ty))))

(defun/pass infer-array-backing-bindings "infer:array-backing" (binding-info mutated body declared)
  "CSTATE-ARRAY-BACKING-LOCALS entries, in the shape EXTRACT-ARRAY-BACKING-LOCALS
   returns, for LET bindings with no type declaration whose init is a MAKE-ARRAY
   that %MAKE-ARRAY-SIMPLE-SPEC recognises: the binding is treated as declared
   with that SIMPLE-ARRAY type. SBCL derives the same type from the call.

   The conditions are the declared ones plus what makes the type a fact rather
   than a promise: the variable is lexical, not boxed, and not assigned in the
   body (MUTATED), so it holds the array the call made for as long as the
   binding lives. A name DECLARED already covers (a declared variable keeps its
   declaration) is skipped, as is one the body declares with any type at all.
   The float kinds keep the gate the declared float kinds have: the fetch is
   only paid for when the variable is read from inside a loop."
  (let ((result '()))
    (dolist (b binding-info)
      (let* ((var (first b))
             (name (var-name var))
             (made (and (not (third b))
                        (second b)
                        (%make-array-simple-spec (second b))))
             ;; (MAKE-ARRAY N :ELEMENT-TYPE (ARRAY-ELEMENT-TYPE V)): the type
             ;; INFER-ARRAY-SPEC-BINDINGS gave it from V's, which is only as
             ;; good as V's, so the fetch declines rather than signals.
             (like (and (not made) (not (third b))
                        (consp (second b)) (eq (car (second b)) 'make-array)
                        (let ((e (find (fourth b) (cstate-array-spec-locals)
                                       :key #'second :test #'eq)))
                          (and e (consp (third (cddr e))) (null (cdr (third (cddr e)))) (cddr e)))))
             ;; A global with a proclaimed SIMPLE-ARRAY type, or a structure slot
             ;; declared to hold one: the declaration is a promise, so the fetch
             ;; declines (as for LIKE) when the value is something else.
             (declared-init (and (not made) (not like) (not (third b))
                                 (second b)
                                 (%declared-init-array-spec (second b))))
             (spec (or made like declared-init))
             (kind (and spec (%simple-array-backing-kind spec)))
             (raw (assoc (fourth b) *raw-array-plan*)))
        (when (and kind
                   (not (member name mutated :test #'string=))
                   (not (assoc name declared :test #'string=))
                   (not (assoc name result :test #'string=))
                   (eq (lookup-local var) (fourth b))
                   (not (boxed-var-p var))
                   (not (%var-type-declared-p body var))
                   (or raw
                       (case kind
                         ((:f64 :f32) (%var-iterated-access-p
                                       body name nil (function %tree-finds-aref-p)))
                         (t t))))
          ;; :MADE: the array is the one this binding's MAKE-ARRAY creates, so
          ;; its element type is known, not only declared (%ELEMENT-STORE-RANGE).
          (push (list name (fourth b) (if raw (second raw) (gen-local "ABACK")) kind
                      (%simple-array-store-narrow spec) (if (or like declared-init) :maybe :made)
                      ;; Rank 2 and 3: the dimensions, a literal or a local the
                      ;; prologue reads the dimension into.
                      (mapcar (lambda (d) (if (integerp d) d (gen-local "ADIM")))
                              (%simple-array-backing-dims spec))
                      (cadr spec))
                result))))
    (nreverse result)))

(defun/pass infer-array-spec-bindings "infer:array-spec" (binding-info mutated &optional sequential-p)
  "CSTATE-ARRAY-SPEC-LOCALS entries for the unassigned lexical bindings whose
   init is a variable with an entry, a MAKE-ARRAY %MAKE-ARRAY-SIMPLE-SPEC
   recognises, or one whose :ELEMENT-TYPE is (ARRAY-ELEMENT-TYPE V) for such a
   V. Each init is looked at in the scope it is evaluated in."
  (let* ((new-keys (mapcar #'fourth binding-info))
         (result '()))
    (labels ((spec-of (sym earlier)
               (and (symbolp sym) sym
                    (not (member (var-name sym) mutated :test #'string=))
                    (let ((inner (and sequential-p
                                      (find (var-name sym) earlier
                                            :key (lambda (b) (var-name (first b)))
                                            :test #'string= :from-end t))))
                      (if inner
                          (cddr (find (fourth inner) result :key #'second :test #'eq))
                          (let ((*cstate* (cstate-with *cstate* +cs-locals+
                                            (remove-if (lambda (e)
                                                         (member (cdr e) new-keys :test #'eq))
                                                       (cstate-locals)))))
                            (array-spec-local sym)))))))
      (loop for tail on binding-info
            for b = (car tail)
            for earlier = (ldiff binding-info tail)
            do (let ((var (first b)) (init (second b)))
                 (when (and (not (third b))
                            init
                            (not (member (var-name var) mutated :test #'string=)))
                   (let ((spec (if (symbolp init)
                                   (spec-of init earlier)
                                   (let ((s (%make-array-simple-spec
                                             init
                                             (lambda (v)
                                               (let ((sp (spec-of v earlier)))
                                                 (and sp (second sp)))))))
                                     (and s (%array-spec-of-type s))))))
                     (when spec
                       (push (list* (var-name var) (fourth b) spec) result)))))))
    result))

(defun %spec-numeric-entries (specs numeric)
  "*numeric-array-locals* entries for the CSTATE-ARRAY-SPEC-LOCALS entries
   SPECS that NUMERIC has none for; an unspecified rank is :ANY."
  (loop for (name key . spec) in specs
        unless (find key numeric :key #'second :test #'eq)
          append (let ((info (%array-type-numeric-info (%array-spec-with-rank spec 1))))
                   (and info
                        (list (list* name key
                                     (if (eq (third spec) '*)
                                         (cons :any (cdr info))
                                         (%array-type-numeric-info spec))))))))

(defun %var-type-declared-p (body var)
  "T when a DECLARE at the head of BODY gives VAR a type, in either spelling.
   Anything that is not a known non-type declaration identifier counts."
  (dolist (form body nil)
    (unless (and (consp form) (eq (car form) 'declare)) (return nil))
    (dolist (decl (cdr form))
      (when (and (consp decl) (symbolp (car decl))
                 (not (member (symbol-name (car decl))
                              '("IGNORE" "IGNORABLE" "DYNAMIC-EXTENT" "SPECIAL"
                                "OPTIMIZE" "INLINE" "NOTINLINE" "FTYPE"
                                "DECLARATION")
                              :test #'string=))
                 (member var (if (string= (symbol-name (car decl)) "TYPE")
                                 (cddr decl)
                                 (cdr decl))
                         :test #'eq))
        (return-from %var-type-declared-p t)))))

(defparameter +iteration-operators+
  '("DO" "DO*" "DOTIMES" "DOLIST" "LOOP" "TAGBODY"
    "DO-SYMBOLS" "DO-EXTERNAL-SYMBOLS" "DO-ALL-SYMBOLS" "MAPHASH")
  "Operators whose body runs more than once. Matched by SYMBOL-NAME, the same
   way the rest of this file recognises operators across the cross-compile
   package split.")

(defvar *local-iteration-macros* '()
  "Names (strings) of the MACROLET macros in scope whose expansion iterates,
   for %VAR-ITERATED-ACCESS-P.")

(defun %tree-has-iteration-operator-p (tree)
  "T when TREE (a macro definition body, templates included) names an operator
   of +ITERATION-OPERATORS+."
  (cond ((symbolp tree)
         (and tree (member (symbol-name tree) +iteration-operators+ :test #'string=) t))
        ;; A template may be quoted, and a quoted constant may be circular.
        ((and (consp tree) (eq (car tree) (quote quote)))
         (%quoted-data-find (lambda (a) (and (symbolp a) (%tree-has-iteration-operator-p a))) (cdr tree)))
        ((consp tree)
         (or (%tree-has-iteration-operator-p (car tree))
             (%tree-has-iteration-operator-p (cdr tree))))
        (t nil)))

(defun %raw-slot-access-of-p (form var layout)
  "T when FORM is (ACCESSOR VAR) for a DEFSTRUCT accessor naming one of the
   structure's RAW slots -- the shape of both a slot read and the place of a
   slot write, since SETF has not expanded yet where this runs.

   Raw specifically, because only a raw slot has anything to gain here. A
   structure whose loop touches only its boxed slots -- an open-addressed hash
   table probing the array in one of them -- would otherwise license a fetch
   that serves nothing inside the loop at all."
  (and (consp form)
       (symbolp (car form))
       (consp (cdr form))
       (null (cddr form))
       (symbolp (cadr form))
       (cadr form)
       (string= (var-name (cadr form)) var)
       (boundp '*struct-accessors*)
       (let ((packed (gethash (car form) *struct-accessors*)))
         (and packed
              (let ((cell (nth (logand packed (1- (ash 1 +slot-version-shift+)))
                               layout)))
                (and cell (>= (car cell) 0)))))
       t))

(defun %tree-finds-raw-access-p (form var layout)
  "T when FORM's tree contains a raw slot access on VAR. Walks CAR and CDR
   rather than mapping, so a dotted form in quoted data cannot break it."
  (cond ((%raw-slot-access-of-p form var layout) t)
        ((and (consp form) (eq (car form) 'quote)) nil)
        ((consp form) (or (%tree-finds-raw-access-p (car form) var layout)
                          (%tree-finds-raw-access-p (cdr form) var layout)))
        (t nil)))

(defun %tree-finds-schar-p (form var &optional layout)
  "T when FORM's tree contains (SCHAR VAR ...) or (CHAR VAR ...) -- the shape of
   both a character read and the place of a character write, since SETF has not
   expanded yet where this runs. LAYOUT is accepted and ignored so this can be
   passed where %TREE-FINDS-RAW-ACCESS-P is."
  (declare (ignore layout))
  (cond ((and (consp form)
              (symbolp (car form))
              (member (symbol-name (car form)) '("SCHAR" "CHAR") :test #'string=)
              (consp (cdr form))
              (symbolp (cadr form))
              (cadr form)
              (string= (var-name (cadr form)) var))
         t)
        ((and (consp form) (eq (car form) 'quote)) nil)
        ((consp form) (or (%tree-finds-schar-p (car form) var)
                          (%tree-finds-schar-p (cdr form) var)))
        (t nil)))

(defun %let-aliases-of (form var)
  "VAR-NAMEs of the variables FORM's LET / LET* / PROG / PROG* forms bind to a
   plain reference to VAR, as in (PROG ((AR AREAL)) ...)."
  (let ((out '()))
    (labels ((walk (x)
               (loop while (consp x)
                     do (let ((f (car x)))
                          (when (and (consp f) (symbolp (car f))
                                     (member (symbol-name (car f)) '("LET" "LET*" "PROG" "PROG*")
                                             :test #'string=)
                                     (consp (cdr f)))
                            (let ((bs (cadr f)))
                              (loop while (consp bs)
                                    do (let ((b (car bs)))
                                         (when (and (consp b) (symbolp (car b)) (car b)
                                                    (consp (cdr b)) (symbolp (cadr b)) (cadr b)
                                                    (string= (var-name (cadr b)) var))
                                           (pushnew (var-name (car b)) out :test #'string=)))
                                       (setq bs (cdr bs)))))
                          (unless (and (consp f) (eq (car f) 'quote))
                            (walk f)))
                        (setq x (cdr x)))))
      (walk (list form)))
    out))

(defun %tree-finds-aref-p (form var &optional layout)
  "T when FORM's tree contains (AREF VAR ...) -- the shape of both an element
   read and the place of an element write, since SETF has not expanded yet
   where this runs -- or a call to an INLINE function with VAR among its
   arguments: its expansion binds a parameter to VAR, and that parameter's
   accesses use VAR's buffer (%ALIAS-ARRAY-BACKING-BINDINGS). That is how
   ironclad reads a word (UB64REF/LE VECTOR OFFSET). LAYOUT is accepted and
   ignored so this can be passed where %TREE-FINDS-RAW-ACCESS-P is."
  (declare (ignore layout))
  (cond ((and (consp form)
              (symbolp (car form))
              (or (string= (symbol-name (car form)) "AREF")
                  (eq (second (second (%simd-name-info (car form)))) :aref))
              (consp (cdr form))
              (symbolp (cadr form))
              (cadr form)
              (string= (var-name (cadr form)) var))
         t)
        ((and (consp form)
              (symbolp (car form))
              (car form)
              (gethash (car form) *inline-defs*)
              (not (local-function-entry (car form)))
              (loop for tail on (cdr form)
                    while (consp tail)
                    thereis (let ((a (car tail)))
                              (and (symbolp a) a (string= (var-name a) var)))))
         t)
        ((and (consp form) (eq (car form) (quote quote))) nil)
        ((consp form) (or (%tree-finds-aref-p (car form) var)
                          (%tree-finds-aref-p (cdr form) var)))
        (t nil)))

(defun %var-iterated-access-p (form var layout &optional (finder (function %tree-finds-raw-access-p)))
  "T when FORM contains an iteration whose body reaches a structure slot of
   VAR -- the only shape the hoist pays for.

   A profitability test, not a correctness one, and deliberately crude in the
   safe direction: a false NO costs a hoist that was available, and it will
   give one for a loop that appears only after macroexpansion, and for a
   function that repeats itself by recursion rather than by looping.

   The question is per variable, and about its RAW slots, because those come
   apart from the body constantly. A tokenizer loops over a string while
   touching its structure's slots a fixed two or three times on either side of
   the loop. An open-addressed hash table probes inside the loop, but through
   the array in a BOXED slot, and reads its raw ones only on the way in. Both
   pay a fetch on every call to save nothing, and both are what asking only
   whether the body iterates got wrong."
  (cond ((not (consp form)) nil)
        ((eq (car form) 'quote) nil)
        ((and (symbolp (car form))
              (or (member (symbol-name (car form)) +iteration-operators+
                          :test #'string=)
                  (member (symbol-name (car form)) *local-iteration-macros*
                          :test #'string=))
              (funcall finder (cdr form) var layout))
         t)
        ;; A MACROLET whose definition builds an iteration (a LOOP in its
        ;; template) makes its uses iterations, though the source shows none.
        ((and (symbolp (car form)) (string= (symbol-name (car form)) "MACROLET")
              (consp (cdr form)) (listp (cadr form)))
         (let ((*local-iteration-macros*
                 (append (loop for d in (cadr form)
                               when (and (consp d) (symbolp (car d))
                                         (%tree-has-iteration-operator-p (cddr d)))
                                 collect (symbol-name (car d)))
                         *local-iteration-macros*)))
           (or (%var-iterated-access-p (cadr form) var layout finder)
               (%var-iterated-access-p (cddr form) var layout finder))))
        (t (or (%var-iterated-access-p (car form) var layout finder)
               (%var-iterated-access-p (cdr form) var layout finder)))))

(defun %tree-has-arith-on-p (form var)
  (cond ((not (consp form)) nil)
        ((eq (car form) 'quote) nil)
        ((and (symbolp (car form))
              (member (symbol-name (car form)) '("+" "-" "*" "1+" "1-") :test #'string=)
              (loop for tail on (cdr form)
                    while (consp tail)
                    thereis (let ((a (car tail)))
                              (and (symbolp a) a (string= (var-name a) var)))))
         t)
        (t (or (%tree-has-arith-on-p (car form) var)
               (%tree-has-arith-on-p (cdr form) var)))))

(defun %tree-finds-index-arith-p (form var &optional layout)
  "T when FORM's tree contains an array access whose subscript does arithmetic
   on VAR."
  (declare (ignore layout))
  (cond ((not (consp form)) nil)
        ((eq (car form) 'quote) nil)
        ((and (symbolp (car form))
              (member (symbol-name (car form))
                      '("AREF" "ROW-MAJOR-AREF" "SVREF" "SCHAR" "CHAR" "BIT" "SBIT")
                      :test #'string=)
              (consp (cdr form))
              (%tree-has-arith-on-p (cddr form) var))
         t)
        (t (or (%tree-finds-index-arith-p (car form) var)
               (%tree-finds-index-arith-p (cdr form) var)))))

(defvar *index-param-unswitch-limit* 300
  "Most conses of a body that %UNSWITCH-INDEX-PARAMS copies.")

(defun %cons-count-within (tree limit)
  "The number of conses in TREE, or NIL once it passes LIMIT."
  (let ((n 0))
    (labels ((walk (x)
               (loop while (consp x)
                     do (when (> (incf n) limit)
                          (return-from %cons-count-within nil))
                        (walk (car x))
                        (setq x (cdr x)))))
      (walk tree)
      n)))

(defun %unswitch-index-params (vars body)
  "BODY with a second copy, taken when each of VARS that a loop's subscript
   arithmetic uses is a (SIGNED-BYTE 32), in which those VARS are declared so."
  (multiple-value-bind (decls rest)
      (let ((head '()) (tail body))
        (loop while (and (cdr tail)
                         (or (stringp (car tail))
                             (and (consp (car tail)) (eq (caar tail) 'declare))))
              do (push (pop tail) head))
        (values (nreverse head) tail))
    (let ((cands
            (and rest
                 (%cons-count-within rest *index-param-unswitch-limit*)
                 (not (%tree-mentions-name-p rest "LOAD-TIME-VALUE"))
                 (loop for v in vars
                       when (and (symbolp v)
                                 (not (global-special-p v))
                                 (not (%tree-mentions-symbol-p decls v))
                                 (%var-iterated-access-p rest (var-name v) nil
                                                         (function %tree-finds-index-arith-p)))
                         collect v))))
      (when cands
        (let ((mutated (find-mutated-and-captured-vars rest (mapcar #'var-name cands))))
          (setq cands (remove-if (lambda (v) (member (var-name v) mutated :test #'string=))
                                 cands))))
      (if (null cands)
          body
          `(,@decls
            (if (and ,@(mapcar (lambda (v) `(typep ,v '(signed-byte 32))) cands))
                (let ,(mapcar (lambda (v) (list v v)) cands)
                  (declare (type (signed-byte 32) ,@cands))
                  ,@rest)
                (progn ,@rest)))))))

(defun %tree-mentions-symbol-p (tree sym)
  (cond ((eq tree sym) t)
        ((%quote-form-p tree) (%quoted-data-find (lambda (a) (eq a sym)) (cdr tree)))
        ((consp tree) (or (%tree-mentions-symbol-p (car tree) sym)
                          (%tree-mentions-symbol-p (cdr tree) sym)))
        (t nil)))

(defun %tree-mentions-name-p (tree name)
  (cond ((and (symbolp tree) tree (string= (symbol-name tree) name)) t)
        ((%quote-form-p tree)
         (%quoted-data-find (lambda (a) (and a (symbolp a) (string= (symbol-name a) name))) (cdr tree)))
        ((consp tree) (or (%tree-mentions-name-p (car tree) name)
                          (%tree-mentions-name-p (cdr tree) name)))
        (t nil)))

(defun %struct-raw-backing-type (spec)
  "(VERSION . LAYOUT) when SPEC names a structure that has raw slot storage, so
   a binding declared to hold one can have that storage fetched once; else NIL."
  (and (symbolp spec)
       spec
       (boundp '*struct-raw-layouts*)
       (gethash spec *struct-raw-layouts*)))

(defun extract-struct-backing-locals (body)
  "Scan the head declare forms of BODY for variables declared to hold a
   structure with raw slot storage, and return CSTATE-STRUCT-BACKING-LOCALS
   entries (NAME KEY . BACKING-SYMBOL) for those whose raw array may be
   fetched once at binding time.

   Both spellings are accepted, (TYPE K-POINT P) and the bare (K-POINT P),
   because DEFSTRUCT defines a type name and CL lets a declaration use it
   directly.

   Excluded on exactly the terms the array version uses: a boxed variable does
   not live in a plain slot, and a variable BODY assigns to may come to hold a
   different instance, whose raw array is a different array. The mutation walk
   only runs when some declaration qualified, so a body with no such
   declaration pays nothing for this.

   Excluded, additionally, unless the variable's slots are reached from inside
   an iteration. The fetch is not free -- a type test, a version test and a
   field load, on every entry to the function -- and it only pays for itself
   when the accesses it serves happen more than once. A body that touches each
   slot once and returns pays the fetch and gains nothing, and measurably
   loses: before this test was here the straight-line vector kernels in
   bench/il-parity ran about 20% slower and emitted five times the code,
   because each access also carries the arm for the fetch having failed.
   See %VAR-ITERATED-ACCESS-P for why the question is per variable.

   Must be called with *locals* bound -- KEY is the variable's slot via
   lookup-local, which STRUCT-BACKING-ENTRY re-checks."
  (let ((cands '()))
    (dolist (form body)
      (unless (and (consp form) (eq (car form) 'declare)) (return))
      (dolist (decl (cdr form))
        (when (consp decl)
          (let* ((typed (eq (car decl) 'type))
                 (spec (if typed (cadr decl) (car decl)))
                 (vars (if typed (cddr decl) (cdr decl)))
                 (info (%struct-raw-backing-type spec)))
            (when info
              (dolist (v vars)
                (when (and (symbolp v) (lookup-local v) (not (boxed-var-p v))
                           (%var-iterated-access-p body (var-name v) (cdr info)))
                  (pushnew (list* (var-name v) v spec info) cands
                           :test #'string= :key #'car))))))))
    (when cands
      (let ((mutated (find-mutated-and-captured-vars body (mapcar #'car cands))))
        (loop for (name . (sym spec . info)) in cands
              unless (member name mutated :test #'string=)
                collect (list* name (lookup-local sym) (gen-local "SBACK")
                               spec (car info) (cdr info)))))))

;;; The raw slot accesses a LET variable has in its body, by structure, for deciding to fetch the
;;; variable's raw slot array once where it is bound. DECLARED variables get that fetch when their
;;; slots are reached from inside an iteration (EXTRACT-STRUCT-BACKING-LOCALS); this serves the
;;; ones that are not declared, which is how most code is written.
(defconstant +struct-backing-min-accesses+ 4
  "How many raw slot accesses on one variable make the fetch (a type test, a version test and a
   field load, at the binding) cheaper than checking each access. Three is not enough: the small
   vector helpers of numeric code (three reads of one structure, inlined in a hot loop) measured
   about 20% slower with the fetch than without; four keeps the gain of the long bodies (an
   n-body step with 6 to 12 accesses per variable) and the helpers' old speed.")

(defun %struct-accesses-on (name forms)
  "(OWNER . ACCESSES) for the variable NAME in FORMS: the structure its accessors belong to and a
   list of the slot indexes read or written; OWNER is :MIXED when more than one structure's
   accessors are applied to it, and NIL when none are."
  (let ((owner nil) (indexes '()))
    (labels ((walk (x)
               (when (and (consp x) (not (eq (car x) 'quote)))
                 (when (and (symbolp (car x)) (consp (cdr x)) (symbolp (cadr x)) (null (cddr x))
                            (cadr x) (string= (var-name (cadr x)) name)
                            (not (local-function-entry (car x))))
                   (let ((idx (gethash (car x) *struct-accessors*))
                         (o (gethash (car x) *struct-accessor-owners*)))
                     (when (and idx o)
                       (cond ((null owner) (setf owner o))
                             ((not (eq owner o)) (setf owner :mixed)))
                       (push (logand idx (1- (ash 1 +slot-version-shift+))) indexes))))
                 (loop for y on x while (consp y) do (walk (car y))))))
      (walk forms))
    (cons owner indexes)))

(defun %symbol-occurrences (name forms &optional only-as-search-seq)
  "How many times the symbol named NAME occurs in FORMS (quoted data excluded). With ONLY-AS-SEARCH-SEQ,
   only the occurrences that are the sequence argument of a POSITION or FIND call."
  (let ((n 0))
    (labels ((walk (x)
               (cond ((and (symbolp x) x (not (keywordp x)))
                      (when (and (not only-as-search-seq) (string= (var-name x) name)) (incf n)))
                     ((and (consp x) (not (member (car x) '(quote declare))))
                      (when (and only-as-search-seq (member (car x) '(position find))
                                 (consp (cdr x)) (consp (cddr x))
                                 (symbolp (caddr x)) (caddr x) (string= (var-name (caddr x)) name))
                        (incf n))
                      (loop for y on x while (consp y) do (walk (car y)))))))
      (walk forms))
    n))

(defun %note-literal-string-bindings (binding-info mutated needs-boxing body)
  "Mark the slot key of each LET variable that is bound to a literal simple string, is never assigned or
   boxed, and is used in BODY only as the sequence argument of POSITION / FIND: those searches can then be
   compiled as searches of a literal string (%POSITION-LITERAL-STRING). Because the only uses are reads
   by those two, nothing can modify or compare the string's identity, so the table built from the
   literal stays right."
  (dolist (b binding-info)
    (let* ((var (first b)) (name (and (symbolp var) var (var-name var))) (init (second b)) (key (fourth b)))
      (when (and name (stringp init) (typep init 'simple-string) (symbolp key) key
                 (not (third b))
                 (eq (lookup-local var) key)
                 (not (boxed-var-p var))
                 (not (member name mutated :test #'string=))
                 (not (member name needs-boxing :test #'string=))
                 (let ((total (%symbol-occurrences name body)))
                   (and (plusp total) (= total (%symbol-occurrences name body t)))))
        (setf (get key 'literal-string) init)))))

(defun/pass infer-struct-backing-bindings "infer:struct-backing" (binding-info mutated body declared)
  "CSTATE-STRUCT-BACKING-LOCALS entries, in the shape EXTRACT-STRUCT-BACKING-LOCALS returns, for
   LET bindings no declaration covers whose body reaches the raw slots of one structure at least
   +STRUCT-BACKING-MIN-ACCESSES+ times: the variable is treated as declared to hold that structure.

   Like a declaration this is a hint, not a fact. The fetch (STRUCT-BACKING-PROLOGUE) answers
   null for anything that is not an instance of that structure at that layout version, and every
   access keeps the arm that is the code it had before, which is also the code that reports the
   errors. What makes the hoisted array the right one for the whole body is that the variable is
   lexical, not boxed and not assigned (MUTATED): an instance never changes its layout or its raw
   storage, so what was fetched at the binding is what every access would find."
  (let ((result '()))
    (dolist (b (if (and (fboundp '%getenv) (funcall '%getenv "DOTCL_NO_STRUCT_BACKING_INFER"))
                   '()      ; switched off, for comparing the same build with and without
                   binding-info))
      (let* ((var (first b))
             (name (var-name var)))
        (when (and (not (third b))
                   (symbolp var) var
                   (lookup-local var)
                   (not (boxed-var-p var))
                   (not (find name declared :key #'car :test #'string=)))
          (let* ((uses (%struct-accesses-on name body))
                 (owner (car uses))
                 (info (and owner (not (eq owner :mixed)) (%struct-raw-backing-type owner))))
            (when info
              (let ((raw (count-if (lambda (i)
                                     (let ((cell (nth i (cdr info))))
                                       (and cell (>= (car cell) 0))))
                                   (cdr uses))))
                (when (>= raw +struct-backing-min-accesses+)
                  (let ((back (gen-local "SBACK")))
                    ;; A variable the body assigns (a LOOP variable) is fetched again at each assignment:
                    ;; COMPILE-SETQ does it (STRUCT-BACKING-REFRESH-INSTRS), and every store to a local
                    ;; goes through it.
                    (when (member name mutated :test #'string=)
                      (setf (get back 'struct-backing-assigned) t))
                    (push (list* name (lookup-local var) back
                                 owner (car info) (cdr info))
                          result)))))))))
    (nreverse result)))

(defun struct-backing-prologue (entries)
  "Instructions that fetch each hoisted raw slot array once, right after the
   variables are bound.

   Unlike ARRAY-BACKING-PROLOGUE this does not check a declaration and does not
   signal. A false declaration, a stale layout version and an instance that
   dropped its raw storage at construction all answer null here, and every
   access site has a null arm that is the code it emitted before -- which is
   also the code that reports the errors. Signalling here would turn an
   instance that reads perfectly well today into an error."
  (loop for e in entries
        append `((:declare-local ,(struct-backing-slot e) ,(if (struct-backing-inline-count e) "LispObject" "Int64[]"))
                 ,@(struct-backing-fetch e))))

(defun struct-backing-fetch (e)
  "The instructions that fetch E's variable's raw slot array (or the instance itself, for a structure
   that keeps its raw slots in fields) into E's local."
  (let ((k (struct-backing-inline-count e)))
    `((:ldloc ,(second e))
      ,@(compile-quoted-cached (struct-backing-type e))
      (:ldc-i4 ,(struct-backing-version e))
      ,@(if k
            `((:ldc-i4 ,k) (:call "Runtime.StructRawInline"))
            '((:call "Runtime.StructRawBacking")))
      (:stloc ,(struct-backing-slot e)))))

(defun struct-backing-refresh-instrs (var)
  "After a store to the local VAR: the fetch again of its raw slot array when VAR has an entry and the
   body assigns it. The fetch answers null for an object that is not an instance of the structure at
   that layout version, and an access then takes the arm it took before there was a fetch. Stack neutral."
  (when (boundp '*cstate*)
    (let ((e (assoc (var-name var) (cstate-struct-backing-locals) :test #'string=)))
      (when (and e (struct-backing-assigned e) (eq (lookup-local var) (second e))
                 (not (boxed-var-p var)))
        (struct-backing-fetch e)))))

(defun extract-numeric-array-locals (body)
  "Scan the head declare forms of BODY for variables declared with an
   simple-array/array/vector type of statically-known rank 1-3 whose element
   type gets an unboxed backing, returning *numeric-array-locals* entries:
   (NAME KEY RANK . :single/:double) for float backing, (NAME KEY RANK LO . HI)
   for integer backing. This lets aref on an array-typed PARAMETER or declared
   local ride the unboxed path -- the fft/mandelbrot kernels' (simple-array
   single-float (1025)) on Runtime.ArefNum*D, an (simple-array fixnum (*))
   walk on Runtime.ArefNum*L -- and not only make-array let-locals, which is
   the only shape that can be PROVEN rather than declared.

   Must be called with *locals* bound (KEY = the var's slot via lookup-local,
   which numeric-array-aref-entry re-checks so a shadow or a re-key
   self-invalidates). The runtime fast paths re-check _numKind, so a caller
   that passes an array with different backing falls back to the boxed path
   rather than corrupting data -- the declaration is a soundness-safe hint."
  (let ((result '()))
    (dolist (form body)
      (unless (and (consp form) (eq (car form) 'declare)) (return))
      (dolist (decl (cdr form))
        (when (and (consp decl) (eq (car decl) 'type))
          (let ((info (or (%array-type-numeric-info (cadr decl))
                          (let ((spec (%array-spec-of-type (cadr decl))))
                            (and spec (eq (third spec) '*)
                                 (cons :any
                                       (cdr (%array-type-numeric-info
                                             (%array-spec-with-rank spec 1)))))))))
            (when info
              (dolist (v (cddr decl))
                (when (and (symbolp v) (lookup-local v) (not (boxed-var-p v)))
                  (pushnew (list* (var-name v) (lookup-local v) info)
                           result :test #'string= :key #'car))))))))
    result))

(defun extract-array-spec-locals (body)
  "CSTATE-ARRAY-SPEC-LOCALS entries for the variables the head declare forms of
   BODY declare with a type %ARRAY-SPEC-OF-TYPE accepts, in either spelling.
   Must be called with *locals* bound."
  (let ((result '()))
    (dolist (form body)
      (unless (and (consp form) (eq (car form) 'declare)) (return))
      (dolist (decl (cdr form))
        (when (consp decl)
          (let* ((typed (eq (car decl) 'type))
                 (spec (%array-spec-of-type (if typed (cadr decl) (car decl)))))
            (when spec
              (dolist (v (if typed (cddr decl) (cdr decl)))
                (when (and (symbolp v) v (lookup-local v) (not (boxed-var-p v)))
                  (pushnew (list* (var-name v) (lookup-local v) spec)
                           result :test #'string= :key #'car))))))))
    result))

;;; ============================================================
;;; Return type inference
;;; ============================================================

(defun extract-declared-var-types (body)
  "Return alist of (var-symbol . type) from declare forms at head of BODY.
  Recognizes (fixnum x y), (double-float x), (type fixnum x y)."
  (let ((types '()))
    (dolist (form body)
      (unless (and (consp form) (eq (car form) 'declare)) (return))
      (dolist (decl (cdr form))
        (when (consp decl)
          (let ((dtype
                  (cond
                    ((member (car decl) '(fixnum double-float single-float
                                                 character boolean bit))
                     (car decl))
                    ((and (eq (car decl) 'type) (symbolp (cadr decl)))
                     (cadr decl))
                    (t nil))))
            (when dtype
              (dolist (v (if (eq (car decl) 'type) (cddr decl) (cdr decl)))
                (when (symbolp v) (push (cons v dtype) types))))))))
    types))

(defun %nonneg-double-expr-p (expr)
  "True when EXPR, a form whose value is a double, is provably not negative (so that its SQRT is
   a real number): a square of one operand, an ABS, a non-negative literal, a sum, product or
   quotient of such forms, or the larger of such forms."
  (cond ((typep expr 'double-float) (>= expr 0d0))
        ((atom expr) nil)
        ((not (symbolp (car expr))) nil)
        ((and (eq (car expr) '*) (= (length expr) 3) (equal (cadr expr) (caddr expr))
              (symbolp (cadr expr)))
         t)
        ((and (eq (car expr) 'abs) (= (length expr) 2)) t)
        ((member (car expr) '(+ * / max))
         (and (cdr expr) (every #'%nonneg-double-expr-p (cdr expr))))
        (t nil)))

(defun infer-expr-return-type (expr var-types self-name)
  "Conservatively infer the return type of EXPR.
  VAR-TYPES is an alist (sym . type). SELF-NAME is the mangled fn name for
  self-recursion detection. Returns 'fixnum, 'double-float, :self-recursive,
  or NIL (unknown). :self-recursive means 'same as the enclosing function',
  handled by meet-inferred-types."
  (cond
    ((integerp expr)
     (when (<= most-negative-fixnum expr most-positive-fixnum) 'fixnum))
    ((typep expr 'double-float) 'double-float)
    ((symbolp expr)
     (cdr (assoc expr var-types)))
    ((and (consp expr) (eq (car expr) 'the) (symbolp (cadr expr)))
     (cadr expr))
    ((and (consp expr) (eq (car expr) 'progn))
     (when (cdr expr)
       (infer-expr-return-type (car (last expr)) var-types self-name)))
    ((and (consp expr) (eq (car expr) 'if))
     (let* ((then-t (infer-expr-return-type (caddr expr) var-types self-name))
            (else-t (if (cdddr expr)
                        (infer-expr-return-type (cadddr expr) var-types self-name)
                        nil)))
       (meet-inferred-types then-t else-t)))
    ;; Operations that cannot leave the fixnum range. A bitwise op on two
    ;; fixnums, and the smaller or larger of two fixnums, is a fixnum by
    ;; construction, so no proof is needed.
    ((and (consp expr) (symbolp (car expr))
          (member (car expr) '(logand logior logxor min max))
          (cdr expr)
          (every (lambda (a)
                   (eq 'fixnum (infer-expr-return-type a var-types self-name)))
                 (cdr expr)))
     'fixnum)
    ;; Operations that CAN leave it. FIXNUM + FIXNUM spans one bit more than a
    ;; fixnum, and (ABS MOST-NEGATIVE-FIXNUM) is not a fixnum either, so
    ;; fixnum-typed operands do not make the result a fixnum -- they make it an
    ;; INTEGER. Answering FIXNUM here was not a missed optimization but a wrong
    ;; answer: it reached *FUNCTION-RETURN-TYPES*, and a caller that bound the
    ;; call in a LET took an Int64 slot for it and then could not unbox the
    ;; bignum the callee had correctly returned.
    ;;
    ;; FIXNUM is still available two ways, and both are decided above: a range
    ;; proof that the value fits, or the writer's own (THE FIXNUM ...), which
    ;; the THE clause answers before this one is reached.
    ((and (consp expr) (symbolp (car expr))
          (member (car expr) '(+ - * 1+ 1- abs))
          (cdr expr)
          (every (lambda (a)
                   (eq 'fixnum (infer-expr-return-type a var-types self-name)))
                 (cdr expr)))
     (if (fixnum-arith-unboxed-safe-p expr) 'fixnum 'integer))
    ;; + - * / of operands that are each a fixnum or a double, one of them a double: a double
    ;; (a fixnum operand is converted to the double's format, as the generic operation does).
    ((and (consp expr) (symbolp (car expr))
          (member (car expr) '(+ - * /))
          (cdr expr)
          (let ((tys (mapcar (lambda (a) (infer-expr-return-type a var-types self-name)) (cdr expr))))
            (and (every (lambda (ty) (member ty '(fixnum double-float))) tys)
                 (member 'double-float tys))))
     'double-float)
    ;; Functions of doubles that return a double: ABS, MIN, MAX, 1+, 1-, SIN, COS, TAN, ATAN, EXP
    ;; (real for every real argument); EXPT of a double and an integer literal; FLOAT of a fixnum or
    ;; double with a double prototype; SQRT of a form that is never negative (SQRT of a negative
    ;; double is a complex number, LOG too, so those are not inferred).
    ((and (consp expr) (symbolp (car expr)) (cdr expr)
          (let ((op (car expr)) (args (cdr expr)))
            (flet ((dbl (a) (eq 'double-float (infer-expr-return-type a var-types self-name))))
              (cond ((member op '(abs 1+ 1- sin cos tan exp))
                     (and (null (cdr args)) (dbl (car args))))
                    ((member op '(min max)) (every #'dbl args))
                    ((eq op 'atan) (and (<= (length args) 2) (every #'dbl args)))
                    ((eq op 'expt) (and (= (length args) 2) (dbl (car args)) (integerp (cadr args))))
                    ((eq op 'float)
                     (and (= (length args) 2) (typep (cadr args) 'double-float)
                          (member (infer-expr-return-type (car args) var-types self-name)
                                  '(fixnum integer double-float))))
                    ((eq op 'sqrt)
                     (and (null (cdr args)) (dbl (car args)) (%nonneg-double-expr-p (car args))))
                    (t nil)))))
     'double-float)
    ;; ash: a non-negative shift can overflow int64, so only infer fixnum when
    ;; the value provably fits: negative shift (right shift), or a constant base
    ;; and shift whose folded result is in int64 range. Must match fixnum-typed-p
    ;; so the native-long return ABI never compiles an overflowing SHL.
    ((and (consp expr) (= (length expr) 3) (eq (car expr) 'ash)
          (eq 'fixnum (infer-expr-return-type (cadr expr) var-types self-name))
          (integerp (caddr expr))
          (let ((n (caddr expr)))
            (or (< n 0)
                (and (integerp (cadr expr))
                     (typep (ash (cadr expr) n) '(signed-byte 64))))))
     'fixnum)
    ;; Self-recursive call
    ((and (consp expr) (symbolp (car expr)) self-name
          (string= (mangle-name (car expr)) self-name))
     :self-recursive)
    (t nil)))

(defun meet-inferred-types (t1 t2)
  "Merge two inferred types. :self-recursive is compatible with any concrete type."
  (cond
    ((equal t1 t2) t1)
    ((eq t1 :self-recursive) t2)
    ((eq t2 :self-recursive) t1)
    (t nil)))

(defun/pass infer-body-return-type "infer:return-type" (body self-name block-name)
  "Infer the return type of a function with BODY and mangled name SELF-NAME.
  Returns a concrete type symbol (e.g. 'fixnum) or NIL if unknown.
  The walk asks for a range proof (FIXNUM-ARITH-UNBOXED-SAFE-P) at every
  arithmetic level, each about the whole tree below it; one *INT-TYPE-MEMO*
  for the walk answers each subform once instead of once per level above it.
  The walk compiles nothing, so the answers stay valid throughout."
  (let* ((var-types (extract-declared-var-types body))
         (last-form (and body (car (last body)))))
    (when last-form
      (let ((ty (let ((*int-type-memo* (or *int-type-memo*
                                           (make-hash-table :test 'eq))))
                  (infer-expr-return-type last-form var-types self-name))))
        (when (and ty (not (eq ty :self-recursive))
                   ;; An early exit can deliver a value of another type.
                   (not (%may-exit-block-p block-name body)))
          ty)))))

;;; A LET whose every variable is read once, where nothing the body evaluates
;;; before the read can tell the difference, is compiled as its body with the
;;; init forms in place of the reads.

(defparameter +let-subst-ops+
  '(+ - * = /= < > <= >= 1+ 1- identity values mod rem logand logior logxor ash
    min max abs aref))

(defun %let-subst-spine (form vars)
  "FORM's operands in evaluation order, as far as it is made of calls to
   +LET-SUBST-OPS+, THE, LOCALLY with OPTIMIZE, and LET inits: (:V I) for a read
   of the Ith of VARS, :CONST, (:SYM S) for another variable, :CALL for an
   operation, :OPAQUE for anything else."
  (let ((acc '()))
    (labels ((walk (form)
               (cond ((symbolp form)
                      (let ((i (position form vars)))
                        (push (cond (i (list :v i))
                                    ((or (null form) (eq form t) (keywordp form)) :const)
                                    ((nth-value 1 (lookup-symbol-macro form)) :opaque)
                                    (t (list :sym form)))
                              acc)))
                     ((atom form) (push :const acc))
                     ((eq (car form) 'quote) (push :const acc))
                     ((not (symbolp (car form))) (push :opaque acc))
                     ((and (eq (car form) 'the) (consp (cdr form)) (consp (cddr form))
                           (null (cdddr form)))
                      (walk (caddr form)))
                     ((and (member (car form) '(locally progn))
                           (not (eq (strip-value-wrappers form) form)))
                      (walk (car (last form))))
                     ((and (member (car form) '(let let*)) (consp (cdr form)) (listp (cadr form)))
                      (dolist (b (if (eq (car form) 'let) (cadr form) (list (car (cadr form)))))
                        (walk (and (consp b) (consp (cdr b)) (cadr b))))
                      (push :opaque acc))
                     ((and (member (car form) +let-subst-ops+)
                           (not (local-function-entry (car form)))
                           (not (macrolet-shadowed-p (car form)))
                           (listp (cdr form)))
                      (dolist (a (cdr form)) (walk a))
                      (push :call acc))
                     (t (push :opaque acc)))))
      (walk form))
    (nreverse acc)))

(defun %let-subst-reachable-syms (form)
  "The symbols where the spine of FORM could reach them once the LETs along it
   are substituted: like %LET-SUBST-SPINE, but also through the last body form
   of a LET. Per LET form, kept in the cdr of *LET-SUBST-SIZE-MEMO*."
  (let ((memo (and *let-subst-size-memo*
                   (or (cdr *let-subst-size-memo*)
                       (setf (cdr *let-subst-size-memo*) (make-hash-table :test 'eq)))))
        (acc '()))
    (labels ((let-syms (form)
               (let ((acc '()))
                 (dolist (b (cadr form))
                   (when (and (consp b) (consp (cdr b)))
                     (setf acc (walk (cadr b) acc))))
                 (if (consp (cddr form)) (walk (car (last form)) acc) acc)))
             (walk (form acc)
               (cond ((symbolp form) (cons form acc))
                     ((or (atom form) (not (symbolp (car form))) (eq (car form) 'quote)) acc)
                     ((and (eq (car form) 'the) (consp (cdr form)) (consp (cddr form)))
                      (walk (caddr form) acc))
                     ((and (member (car form) '(locally progn)) (consp (cdr form)))
                      (walk (car (last form)) acc))
                     ((and (member (car form) '(let let*)) (consp (cdr form)) (listp (cadr form)))
                      (append (if memo
                                  (multiple-value-bind (syms found) (gethash form memo)
                                    (if found
                                        syms
                                        (setf (gethash form memo) (let-syms form))))
                                  (let-syms form))
                              acc))
                     ((and (member (car form) +let-subst-ops+) (listp (cdr form)))
                      (dolist (a (cdr form) acc) (setf acc (walk a acc))))
                     (t acc))))
      (setf acc (walk form acc)))
    acc))

(defun %let-subst-reachable-p (form vars)
  "True when every one of VARS occurs where the spine of FORM could reach it
   once the LETs along it are substituted (see %LET-SUBST-REACHABLE-SYMS)."
  (let ((syms (%let-subst-reachable-syms form)))
    (every (lambda (v) (member v syms :test #'eq)) vars)))

(defun %count-symbol (sym form limit)
  "Occurrences of SYM in the tree FORM, or NIL when FORM has more than LIMIT conses."
  (let ((n 0) (budget limit))
    (labels ((walk (x)
               (loop
                 (cond ((eq x sym) (incf n) (return))
                       ((atom x) (return))
                       ((< (decf budget) 0) (return-from %count-symbol nil))
                       (t (walk (car x)) (setf x (cdr x)))))))
      (walk form))
    n))

(defvar *let-subst-size-memo* nil
  "NIL, or a cons whose car is NIL or an EQ table from LET forms to their
   %LET-SUBST-SIZE (NIL when too big), so a chain of nested LETs is measured
   once rather than once per level. Its cdr is the same for
   %LET-SUBST-REACHABLE-SYMS.")

(defun %let-subst-size (form limit)
  "The conses in FORM, or NIL when there are more than LIMIT."
  (let ((memo (and *let-subst-size-memo*
                   (or (car *let-subst-size-memo*)
                       (setf (car *let-subst-size-memo*) (make-hash-table :test 'eq))))))
    (labels ((size (x budget)
               (if (and memo (consp x) (member (car x) '(let let*)))
                   (multiple-value-bind (s found) (gethash x memo)
                     (unless found
                       (setf (gethash x memo) nil)
                       (setf s (conses x limit))
                       (setf (gethash x memo) s))
                     (and s (<= s budget) s))
                   (conses x budget)))
             (conses (x budget)
               (let ((n 0))
                 (loop
                   (cond ((atom x) (return n))
                         ((< (decf budget) 0) (return nil))
                         (t (incf n)
                            (unless (atom (car x))
                              (let ((s (size (car x) budget)))
                                (unless s (return nil))
                                (incf n s)
                                (decf budget s)))
                            (setf x (cdr x))))))))
      (size form limit))))

(defun %let-subst-effectless-p (init)
  "True for a call of integer arithmetic on variables, constants and other such calls: it changes
   nothing and answers a number, so evaluating it later (at its one read) or earlier is unobservable.
   Not an array, so a LET that binds it and reads it once may be substituted into an AREF subscript."
  (and (consp init)
       (member (car init) (quote (+ - 1+ 1- * logand logior logxor ash)))
       (not (local-function-entry (car init)))
       (not (macrolet-shadowed-p (car init)))
       (null (cdr (last init)))
       (every (lambda (a) (or (%let-subst-pure-p a) (%let-subst-effectless-p a))) (cdr init))))

(defun %let-subst-movable-p (init)
  (or (%let-subst-pure-p init) (%let-subst-effectless-p init)))

(defun %let-subst-pure-p (init)
  (or (and (atom init) (not (symbolp init)))
      (and (consp init) (eq (car init) 'quote))
      (and (symbolp init)
           (or (null init) (eq init t) (keywordp init)
               (and (lookup-local init)
                    (not (special-var-p init))
                    (not (nth-value 1 (lookup-symbol-macro init))))))))

(defun %let-subst-normalize (form)
  "FORM with the LETs along its evaluation spine (see %LET-SUBST-SPINE)
   substituted where LET-SUBSTITUTE-SINGLE-READS allows."
  (cond ((atom form) form)
        ((not (symbolp (car form))) form)
        ((and (eq (car form) 'the) (consp (cdr form)) (consp (cddr form)) (null (cdddr form)))
         (list 'the (cadr form) (%let-subst-normalize (caddr form))))
        ((and (member (car form) '(locally progn))
              (not (eq (strip-value-wrappers form) form)))
         (append (butlast form) (list (%let-subst-normalize (car (last form))))))
        ((and (member (car form) '(let let*)) (consp (cdr form)) (listp (cadr form))
              (or (eq (car form) 'let) (and (consp (cadr form)) (null (cdr (cadr form))))))
         (let ((new (let-substitute-single-reads (cadr form) (cddr form))))
           (if new (%let-subst-normalize new) form)))
        ((and (member (car form) +let-subst-ops+)
              (not (local-function-entry (car form)))
              (not (macrolet-shadowed-p (car form)))
              (listp (cdr form)))
         (cons (car form) (mapcar #'%let-subst-normalize (cdr form))))
        (t form)))

(defun %let-subst-hidden-reads-p (form)
  "Can expanding a macro in FORM read a variable the tree does not show? A macro
   can build the name from data the walk cannot see into (SBCL's backquote reads
   ,X as a structure), and a symbol macro expands to another name. Macros of
   COMMON-LISP expand only to what their arguments show."
  (let ((cl (find-package "COMMON-LISP")))
    (labels ((walk (x)
               (loop
                 (cond ((symbolp x)
                        (return (and x (%symbol-macro-name-p x))))
                       ((atom x) (return nil))
                       ((eq (car x) 'quote) (return nil))
                       ((and (symbolp (car x))
                             (not (eq (symbol-package (car x)) cl))
                             (not (%lexical-function-p (car x)))
                             (find-macro-expander (car x)))
                        (return t))
                       ((walk (car x)) (return t))
                       (t (setf x (cdr x)))))))
      (walk form))))

;;; A LET variable bound to an integer literal and only read, through the plain
;;; arithmetic and comparison operations (and IF / THE / PROGN around them), is
;;; replaced by the literal, and the comparisons and MIN / MAX / + / - / * of
;;; literals that result are folded. Coalton's (bits:shift 13 x) is
;;; (let ((k 13)) (if (< k 0) (ash x (max k -32)) (ash x (min k 32)))): with the
;;; constant in place the IF is decided and the ASH has a literal count.

(defparameter +let-const-ops+
  (append '(zerop plusp minusp lognot not and or when unless) +let-subst-ops+))

(defun %let-const-fold (op args)
  "The integer OP gives for the integer literals ARGS, or NIL when it is not
   one of the folded operations or the answer is not a small integer."
  (when (every #'integerp args)
    (let ((v (case op
               (< (and (cdr args) (apply #'< args) :true))
               (> (and (cdr args) (apply #'> args) :true))
               (<= (and (cdr args) (apply #'<= args) :true))
               (>= (and (cdr args) (apply #'>= args) :true))
               (= (and (cdr args) (apply #'= args) :true))
               ((min max) (and args (apply op args)))
               ((+ - *) (and args (apply op args)))
               (t :none))))
      (cond ((eq v :none) nil)
            ((member op '(< > <= >= =))
             (and (cdr args) (list (if (eq v :true) t nil))))
            ((and (integerp v) (< (integer-length v) 62)) (list v))))))

(defun %let-const-literal-p (x)
  "T for a literal a LET variable is substituted by: a small integer or a character."
  (or (typep x '(signed-byte 61)) (characterp x)))

(defun %let-const-subst (form var val)
  "FORM with the reads of VAR replaced by VAL, or :FAIL when VAR occurs
   anywhere but as an operand of the plain operations walked here."
  (labels ((fail () (return-from %let-const-subst :fail))
           (walk (x)
             (cond ((eq x var) val)
                   ((atom x) x)
                   ((eq (car x) 'quote) x)
                   ((not (symbolp (car x)))
                    (if (eql (%count-symbol var x 2000) 0) x (fail)))
                   ((and (eq (car x) 'the) (consp (cdr x)) (consp (cddr x)) (null (cdddr x)))
                    (list 'the (cadr x) (walk (caddr x))))
                   ;; (block name form): the body of an inlined function
                   ((and (eq (car x) 'block) (consp (cdr x)) (symbolp (cadr x)) (consp (cddr x))
                         (null (cdddr x)))
                    (list 'block (cadr x) (walk (caddr x))))
                   ;; (char-code #\c) is its code
                   ((and (eq (car x) 'char-code) (consp (cdr x)) (null (cddr x))
                         (not (local-function-entry 'char-code))
                         (not (macrolet-shadowed-p 'char-code)))
                    (let ((a (walk (cadr x))))
                      (if (characterp a) (char-code a) (list 'char-code a))))
                   ((and (eq (car x) 'if) (listp (cdr x)) (<= 2 (length (cdr x)) 3)
                         (null (cdr (last x))))
                    (let* ((test (walk (cadr x)))
                           (then (walk (caddr x)))
                           (else (and (cdddr x) (walk (cadddr x)))))
                      (cond ((or (eq test t) (integerp test)) then)
                            ((null test) else)
                            (t (if (cdddr x) (list 'if test then else) (list 'if test then))))))
                   ((and (member (car x) (cons 'progn +let-const-ops+))
                         (not (local-function-entry (car x)))
                         (not (macrolet-shadowed-p (car x)))
                         (listp (cdr x)) (null (cdr (last x))))
                    (let* ((args (mapcar #'walk (cdr x)))
                           (folded (and (not (member (car x) '(progn not and or when unless)))
                                        (%let-const-fold (car x) args))))
                      (if folded (car folded) (cons (car x) args))))
                   (t (if (eql (%count-symbol var x 2000) 0) x (fail))))))
    (walk form)))

(defun %let-const-form (form)
  "FORM, a LET or LET*, with its integer-literal variables substituted, or NIL."
  (and (or (eq (car form) 'let)
           (and (consp (cadr form)) (null (cdr (cadr form)))))
       (%let-substitute-constants (cadr form) (cddr form))))

(defun %let-substitute-constants (bindings body)
  "The LET of BINDINGS and BODY with its integer-literal variables replaced in
   the body (see above), or NIL."
  (when (and (not *emit-source-lines*)
             (consp bindings)
             (every (lambda (b) (and (consp b) (symbolp (car b)) (consp (cdr b)) (null (cddr b))))
                    bindings)
             (some (lambda (b) (%let-const-literal-p (cadr b))) bindings))
    (let* ((decls (loop for f in body while (and (consp f) (eq (car f) 'declare)) collect f))
           (forms (nthcdr (length decls) body))
           (vars (mapcar #'car bindings)))
      (when (and (consp forms) (null (cdr forms))
                 (= (length (remove-duplicates vars)) (length vars))
                 (every (lambda (d)
                          (every (lambda (spec)
                                   (and (consp spec) (member (car spec) '(ignore ignorable))))
                                 (cdr d)))
                        decls)
                 (some (lambda (b)
                         (and (%let-const-literal-p (cadr b))
                              (let ((n (%count-symbol (car b) (car forms) 2000)))
                                (and n (> n 0)))))
                       bindings)
                 (%let-subst-size (car forms) 2000)
                 (not (%let-subst-hidden-reads-p (car forms))))
        (let ((rest '()) (new (car forms)) (did nil))
          (dolist (b bindings)
            (let ((v (car b)))
              (if (and (%let-const-literal-p (cadr b))
                       (let ((n (%count-symbol v new 2000))) (and n (> n 0)))
                       (not (constant-binding-name-p v))
                       (not (special-var-p v))
                       (not (nth-value 1 (lookup-symbol-macro v))))
                  (let ((r (%let-const-subst new v (cadr b))))
                    (if (eq r :fail)
                        (push b rest)
                        (setf new r did t)))
                  (push b rest))))
          (when did
            (let ((rest (nreverse rest)))
              (if rest
                  `(let ,rest
                     ,@(let ((names (mapcar #'car rest)))
                         (loop for d in decls
                               for specs = (loop for spec in (cdr d)
                                                 for ns = (remove-if-not (lambda (n) (member n names))
                                                                         (cdr spec))
                                                 when ns collect (cons (car spec) ns))
                               when specs collect `(declare ,@specs)))
                     ,new)
                  (or new '(progn nil))))))))))

(defun let-substitute-single-reads (bindings body)
  "The LET of BINDINGS and BODY as its body with each init form in place of the
   one read of its variable, or NIL (see above)."
  (or (%let-substitute-constants bindings body)
      (%let-substitute-single-reads-1 bindings body)))

(defun %let-subst-reorder-safe-p (inits pure pos)
  "True when no variable that a movable init of INITS reads can change between the two places it
   would be read: an unmovable init that the substituted form evaluates on the other side of it
   (PURE and POS give which inits are movable and where each one ends up in the spine) does not
   mention the variable, calls no local function and hides no read or write behind a macro, and the
   variable is not one a closure assigns."
  (flet ((reads (form)
           (let ((acc '()))
             (labels ((walk (x)
                        (cond ((symbolp x)
                               (when (and x (not (eq x t)) (not (keywordp x))) (pushnew x acc)))
                              ((atom x))
                              ((eq (car x) 'quote))
                              (t (loop (walk (car x))
                                       (setf x (cdr x))
                                       (unless (consp x) (return)))))))
               (walk (if (and (consp form) (not (eq (car form) (quote quote)))) (cdr form) form)))
             acc))
         (calls-local-p (form)
           (labels ((walk (x)
                      (cond ((symbolp x) (and x (local-function-entry x) t))
                            ((atom x) nil)
                            ((eq (car x) 'quote) nil)
                            (t (or (walk (car x)) (walk (cdr x)))))))
             (walk form))))
    (loop for i from 0
          for init in inits
          for pure-i in pure
          for at in pos
          always
          (or (not pure-i)
              (let ((vars (reads init)))
                (or (null vars)
                    (loop for j from 0
                          for other in inits
                          for pure-j in pure
                          for other-at in pos
                          always
                          (or pure-j
                              (if (< i j) (< at other-at) (< other-at at))
                              (and (notany #'boxed-var-p vars)
                                   (every (lambda (v) (eql (%count-symbol v other 2000) 0)) vars)
                                   (not (calls-local-p other))
                                   (not (%let-subst-hidden-reads-p other)))))))))))

(defun %let-substitute-single-reads-1 (bindings body)
  (when (and (not *emit-source-lines*)
             (consp bindings)
             (<= (length bindings) 8)
             (every (lambda (b) (and (consp b) (symbolp (car b))
                                     (not (constant-binding-name-p (car b)))
                                     (consp (cdr b)) (null (cddr b))))
                    bindings))
    (let* ((vars (mapcar #'car bindings))
           (inits (mapcar #'cadr bindings))
           (decls (loop for f in body while (and (consp f) (eq (car f) 'declare)) collect f))
           (forms (nthcdr (length decls) body)))
      (when (and (consp forms) (null (cdr forms))
                 (= (length (remove-duplicates vars)) (length vars))
                 (notany #'special-var-p vars)
                 (notany (lambda (v) (nth-value 1 (lookup-symbol-macro v))) vars)
                 (every (lambda (d)
                          (every (lambda (spec)
                                   (and (consp spec) (member (car spec) '(ignore ignorable))
                                        (every (lambda (n) (member n vars)) (cdr spec))))
                                 (cdr d)))
                        decls)
                 (%let-subst-size (car forms) 2000)
                 ;; AREF is a substituted operation only for inits that are variables or
                 ;; constants: an allocation bound here may be held as a bare array (a
                 ;; LET whose init is a MAKE-ARRAY) and substituting it would lose that.
                 (or (every (function %let-subst-movable-p) inits)
                     (eql (%count-symbol 'aref (car forms) 2000) 0))
                 (%let-subst-reachable-p (car forms) vars)
                 (not (%let-subst-hidden-reads-p (car forms)))
                 (progn (setf forms (list (%let-subst-normalize (car forms))))
                        (every (lambda (v) (eql (%count-symbol v (car forms) 2000) 1)) vars)))
        (let* ((spine (%let-subst-spine (car forms) vars))
               (pos (mapcar (lambda (i) (position (list :v i) spine :test #'equal))
                            (loop for i below (length vars) collect i)))
               (pure (mapcar (function %let-subst-movable-p) inits)))
          (when (and (notany #'null pos)
                     (%let-subst-reorder-safe-p inits pure pos)
                     (loop for i from 0 for p in pos for pure-p in pure for init in inits
                           always
                           (if pure-p
                               (or (and (not (symbolp init)) (not (%let-subst-effectless-p init)))
                                   (and (consp init) (%let-subst-effectless-p init)
                                        (not (member :opaque (subseq spine 0 p))))
                                   (and (symbolp init)
                                   (and (loop for e in inits for e-pure in pure
                                              never (and (not e-pure)
                                                         (not (eql (%count-symbol init e 2000) 0))))
                                        (not (member :opaque (subseq spine 0 p))))))
                               (loop for e in (subseq spine 0 p)
                                     always (or (eq e :const)
                                                (and (consp e) (eq (car e) :v)
                                                     (or (< (cadr e) i)
                                                         (nth (cadr e) pure))))))))
            (labels ((tail-var (x)
                       (loop (cond ((and (consp x) (eq (car x) 'the) (consp (cdr x)) (consp (cddr x)))
                                    (setf x (caddr x)))
                                   ((and (consp x) (member (car x) '(locally progn)))
                                    (setf x (car (last x))))
                                   (t (return x)))))
                     (subst-form (x)
                       (cond ((symbolp x)
                              (let ((i (position x vars)))
                                (if i
                                    (let ((init (nth i inits)))
                                      (if (and (consp init) (eq x (tail-var (car forms))))
                                          (list 'values init)
                                          init))
                                    x)))
                             ((atom x) x)
                             (t (let ((a (subst-form (car x)))
                                      (d (subst-form (cdr x))))
                                  (if (and (eq a (car x)) (eq d (cdr x))) x (cons a d)))))))
              (subst-form (car forms)))))))))

;;; A LET binding one variable to a new structure that only has its slots read
;;; and its type tested -- directly or through LETs that rename it -- is
;;; compiled with the slot values in variables of their own and no structure.
;;; Coalton's MATCH on a tuple built in place, (match (Tuple a b) ...), is this.

(defun %sra-struct-chain (name)
  "NAME and the structures it includes, nearest first."
  (loop for n = name then (getf (gethash n *struct-info*) :parent)
        while n collect n))

(defun %sra-constructor-parts (init)
  "For INIT, a form that only builds a standard structure, the list
   (NAME BINDINGS PRE SLOTS): BINDINGS evaluate the arguments left to right
   into fresh variables, PRE are the slot type checks to run on them, SLOTS
   gives each slot's value (a variable of BINDINGS or a constant). NIL when INIT
   is not such a form."
  (labels ((make-struct-p (f)
             (and (consp f) (eq (car f) '%make-struct) (consp (cdr f))
                  (consp (cadr f)) (eq (car (cadr f)) 'quote)
                  (symbolp (cadr (cadr f))) (cadr (cadr f))
                  (gethash (cadr (cadr f)) *struct-info*)
                  (null (getf (gethash (cadr (cadr f)) *struct-info*) :type-option))))
           (from-binding-form (f)
             ;; (LET[*] ((p a) ...) [decls] [(block n] [(progn checks...] (%make-struct ...)))
             (when (and (consp f) (member (car f) '(let let*)) (consp (cdr f))
                        (listp (cadr f)))
               (let* ((bs (cadr f))
                      (rest (cddr f))
                      (decls (loop while (and (consp rest) (consp (car rest))
                                              (eq (caar rest) 'declare))
                                   collect (pop rest))))
                 (when (and (every (lambda (b) (and (consp b) (symbolp (car b)) (car b)
                                                    (consp (cdr b)) (null (cddr b))
                                                    (not (special-var-p (car b)))))
                                   bs)
                            (every (lambda (d)
                                     (every (lambda (sp)
                                              (and (consp sp)
                                                   (member (car sp) '(ignore ignorable type))))
                                            (cdr d)))
                                   decls)
                            (consp rest) (null (cdr rest)))
                   (let ((body (car rest)))
                     (when (and (consp body) (eq (car body) 'block) (consp (cdr body))
                                (consp (cddr body)))
                       (let ((forms (cddr body)))
                         (when (and (stringp (car forms)) (cdr forms))
                           (pop forms))
                         (setf body (if (null (cdr forms)) (car forms) :none))))
                     (let ((checks '()))
                       (when (and (consp body) (eq (car body) 'progn))
                         (setf checks (butlast (cdr body))
                               body (car (last body))))
                       (when (and (make-struct-p body)
                                  (every (lambda (c) (and (consp c) (eq (car c) '%check-slot-type)))
                                         checks))
                         (let* ((vars (mapcar #'car bs))
                                (temps (mapcar (lambda (v) (gensym (symbol-name v))) vars))
                                (alist (mapcar #'cons vars temps)))
                           (when (every (lambda (x) (or (member x vars) (and (constantp x) (not (symbolp x)))
                                                        (and (consp x) (eq (car x) 'quote))
                                                        (null x) (eq x t) (keywordp x)))
                                        (cddr body))
                             (list (cadr (cadr body))
                                   (mapcar (lambda (b tmp) (list tmp (cadr b))) bs temps)
                                   (append (mapcar (lambda (d)
                                                     `(declare
                                                       ,@(mapcar (lambda (sp)
                                                                   (if (eq (car sp) 'type)
                                                                       (list* 'type (cadr sp) (sublis alist (cddr sp)))
                                                                       (cons (car sp) (sublis alist (cdr sp)))))
                                                                 (cdr d))))
                                                   decls)
                                           (mapcar (lambda (c)
                                                     (list* (car c)
                                                            (let ((a (assoc (cadr c) alist)))
                                                              (if a (cdr a) (cadr c)))
                                                            (cddr c)))
                                                   checks))
                                   (sublis alist (cddr body)))))))))))))
    (cond ((make-struct-p init)
           (let ((temps (mapcar (lambda (a) (declare (ignore a)) (gensym "SLOT")) (cddr init))))
             (list (cadr (cadr init))
                   (mapcar #'list temps (cddr init))
                   '()
                   temps)))
          ((and (consp init) (symbolp (car init)) (car init)
                (not (local-function-entry (car init)))
                (not (macrolet-shadowed-p (car init))))
           (let ((entry (gethash (car init) *struct-keyword-ctors*)))
             (if entry
                 (let ((direct (%struct-ctor-direct-form entry (cdr init))))
                   (cond ((null direct) nil)
                         ((make-struct-p direct) (%sra-constructor-parts direct))
                         (t (from-binding-form direct))))
                 (when (gethash (car init) *inline-defs*)
                   (from-binding-form (maybe-expand-inline (car init) init)))))))))

(defun %sra-rewrite-body (forms var name slots)
  "FORMS with every use of VAR, an instance of structure NAME whose slot values
   are the variables SLOTS, replaced, or :FAIL when some use needs the object."
  (let ((chain (%sra-struct-chain name)))
    (labels ((fail () (throw '%sra :fail))
             (struct-type-known (ty)
               (cond ((member ty chain) t)
                     ((member ty '(t structure-object)) t)
                     ((and (symbolp ty) (gethash ty *struct-info*)) nil)
                     (t (fail))))
             (alias-p (x aliases) (and (symbolp x) x (member x aliases)))
             (rw (x aliases)
               (cond ((alias-p x aliases) (fail))
                     ((atom x) x)
                     ((eq (car x) 'quote) x)
                     ((and (eq (car x) 'setf)
                           (consp (cdr x)) (consp (cadr x))
                           (symbolp (car (cadr x)))
                           (consp (cdr (cadr x))) (null (cddr (cadr x)))
                           (alias-p (cadr (cadr x)) aliases)
                           (gethash (car (cadr x)) *struct-accessors*))
                      (fail))
                     ;; A place macro whose place is the accessor of a :READ-ONLY slot has to reach the
                     ;; ordinary expansion, which signals the undefined SETF function; rewritten to
                     ;; the slot variable it would assign it silently.
                     ((and (symbolp (car x))
                           (member (car x) '(push pushnew pop incf decf rotatef shiftf psetf remf))
                           (not (local-function-entry (car x)))
                           (not (macrolet-shadowed-p (car x)))
                           (some (lambda (a)
                                   (and (consp a) (symbolp (car a)) (consp (cdr a)) (null (cddr a))
                                        (alias-p (cadr a) aliases)
                                        (gethash (car a) *struct-accessors*)
                                        (let* ((owner (gethash (car a) *struct-accessor-owners*))
                                               (idx (ldb (byte +slot-version-shift+ 0)
                                                         (gethash (car a) *struct-accessors*)))
                                               (slot (and owner (nth idx (getf (gethash owner *struct-info*) :slots)))))
                                          (or (null slot) (getf (cddr slot) :read-only)))))
                                 (cdr x)))
                      (fail))
                     ((and (symbolp (car x)) (consp (cdr x)) (null (cddr x))
                           (alias-p (cadr x) aliases)
                           (gethash (car x) *struct-accessors*))
                      (let ((owner (gethash (car x) *struct-accessor-owners*))
                            (idx (ldb (byte +slot-version-shift+ 0)
                                      (gethash (car x) *struct-accessors*))))
                        (unless (and (member owner chain)
                                     (not (local-function-entry (car x)))
                                     (not (macrolet-shadowed-p (car x)))
                                     (< idx (length slots)))
                          (fail))
                        (nth idx slots)))
                     ((and (eq (car x) 'typep) (consp (cdr x)) (alias-p (cadr x) aliases)
                           (consp (cddr x)) (null (cdddr x))
                           (consp (caddr x)) (eq (car (caddr x)) 'quote)
                           (not (local-function-entry 'typep)))
                      (struct-type-known (cadr (caddr x))))
                     ((and (member (car x) '(let let*)) (consp (cdr x))
                           (consp (cadr x)) (null (cdr (cadr x)))
                           (consp (car (cadr x))) (symbolp (car (car (cadr x))))
                           (consp (cdr (car (cadr x))))
                           (alias-p (cadr (car (cadr x))) aliases))
                      (let* ((m (car (car (cadr x))))
                             (rest (cddr x))
                             (decls (loop while (and (consp rest) (consp (car rest))
                                                     (eq (caar rest) 'declare))
                                          collect (pop rest))))
                        (when (or (null m) (special-var-p m)
                                  (nth-value 1 (lookup-symbol-macro m)))
                          (fail))
                        `(locally
                             ,@(drop-decls decls m)
                           ,@(mapcar (lambda (f) (rw f (cons m aliases))) rest))))
                     ((and (member (car x) '(flet labels macrolet))
                           (consp (cdr x)) (listp (cadr x))
                           (some (lambda (b) (and (consp b)
                                                  (or (eq (car b) 'typep)
                                                      (gethash (car b) *struct-accessors*))))
                                 (cadr x)))
                      (fail))
                     (t (let ((a (rw (car x) aliases))
                              (d (rw-list (cdr x) aliases)))
                          (if (and (eq a (car x)) (eq d (cdr x))) x (cons a d))))))
             (rw-list (l aliases)
               (cond ((alias-p l aliases) (fail))
                     ((atom l) l)
                     (t (let ((a (rw (car l) aliases))
                              (d (rw-list (cdr l) aliases)))
                          (if (and (eq a (car l)) (eq d (cdr l))) l (cons a d))))))
             (drop-decls (decls v)
               (loop for d in decls
                     for specs = (loop for sp in (cdr d)
                                       unless (and (consp sp) (member v (cdr sp)))
                                         collect sp
                                       when (and (consp sp) (member v (cdr sp)))
                                         do (unless (case (car sp)
                                                      ((ignore ignorable dynamic-extent) t)
                                                      (type (struct-type-known (cadr sp)))
                                                      (t nil))
                                              (fail)))
                     when specs collect `(declare ,@specs))))
      (catch '%sra
        (list (drop-decls (loop for f in forms while (and (consp f) (eq (car f) 'declare))
                                collect f)
                          var)
              (mapcar (lambda (f) (rw f (list var)))
                      (loop for tail on forms
                            unless (and (consp (car tail)) (eq (caar tail) 'declare))
                              return tail)))))))

(defun %sra-slots-safe-p (name)
  "True when no slot of structure NAME has a type check that a store through
   SETF of an accessor would have to make."
  (every (lambda (s)
           (or (getf (cddr s) :read-only)
               (member (getf (cddr s) :type) '(nil t))))
         (getf (gethash name *struct-info*) :slots)))

(defun %sra-constructor-candidate-p (init)
  "False when %SRA-CONSTRUCTOR-PARTS of INIT is certainly NIL."
  (and (consp init) (symbolp (car init)) (car init)
       (or (eq (car init) '%make-struct)
           (gethash (car init) *struct-keyword-ctors*)
           (gethash (car init) *inline-defs*))
       t))

(defun let-scalar-replace-struct (bindings body)
  "The LET of BINDINGS and BODY without the structure its one variable is bound
   to, or NIL (see above)."
  (when (and (not *emit-source-lines*)
             (consp bindings) (null (cdr bindings))
             (consp (car bindings)) (symbolp (caar bindings)) (caar bindings)
             (consp (cdar bindings)) (null (cddar bindings))
             (consp (cadar bindings)))
    (let ((var (caar bindings))
          (init (cadar bindings)))
      (when (and (not (special-var-p var))
                 (not (nth-value 1 (lookup-symbol-macro var)))
                 (not (constant-binding-name-p var))
                 (%sra-constructor-candidate-p init)
                 (eql 0 (%sra-bare-uses var body)))
        (let ((parts (%sra-constructor-parts init)))
          (when (and parts (%sra-slots-safe-p (first parts)))
            (destructuring-bind (name binds pre slot-forms) parts
              (let* ((slot-temps (mapcar (lambda (f) (if (and (symbolp f) f (not (eq f t))
                                                              (not (keywordp f)))
                                                         f
                                                         (gensym "K")))
                                         slot-forms))
                     (const-binds (loop for f in slot-forms for tmp in slot-temps
                                        unless (eq f tmp) collect (list tmp f)))
                     (new (%sra-rewrite-body body var name slot-temps)))
                (unless (eq new :fail)
                  (let ((pre-decls (remove-if-not (lambda (f) (and (consp f) (eq (car f) 'declare))) pre))
                        (pre-checks (remove-if (lambda (f) (and (consp f) (eq (car f) 'declare))) pre)))
                    `(let* (,@binds ,@const-binds)
                       ,@pre-decls
                       ,@pre-checks
                       (locally ,@(first new) ,@(second new)))))))))))))

(defun %sra-bare-uses (var body)
  "How many times VAR occurs in BODY other than as (F VAR) for a symbol F, the
   init of a one-variable LET or LET*, or in a declaration; NIL past a size limit.
   A cheap screen before the structure's definition is looked up."
  (let ((n 0) (budget 4000))
    (labels ((walk (x)
               (when (< (decf budget) 0) (return-from %sra-bare-uses nil))
               (cond ((eq x var) (incf n))
                     ((atom x))
                     ((eq (car x) 'quote))
                     ((eq (car x) 'declare))
                     ((and (symbolp (car x)) (consp (cdr x)) (eq (cadr x) var)
                           (or (null (cddr x))
                               (and (eq (car x) 'typep) (consp (cddr x)) (null (cdddr x)))))
                      (when (eq (car x) 'typep) (walk (caddr x))))
                     ((and (member (car x) '(let let*)) (consp (cdr x))
                           (consp (cadr x)) (null (cdr (cadr x)))
                           (consp (car (cadr x))) (consp (cdr (car (cadr x))))
                           (eq (cadr (car (cadr x))) var))
                      (walk (cddr x)))
                     (t (loop for tail = x then (cdr tail)
                              while (consp tail) do (walk (car tail))
                              finally (when (eq tail var) (incf n)))))))
      (walk body))
    n))

;;; Census of the structure slot accesses on let-bound variables, for deciding whether the layout
;;; check of an accessor can be shared by the accesses on one variable. It only counts: set
;;; DOTCL_STRUCT_CENSUS=1 and each LET that has such a variable prints one line per variable to the
;;; error output at compile time. Nothing it does reaches the code that is generated.
(defun %census-enabled-p ()
  ;; %GETENV is the runtime's; the host Lisp that cross-compiles this file has none (and no census).
  (and (fboundp '%getenv) (funcall '%getenv "DOTCL_STRUCT_CENSUS")))

(defun %struct-census-raw-type-p (ty)
  (or (member ty '(double-float single-float long-float short-float fixnum))
      (and (consp ty) (member (car ty) '(double-float single-float signed-byte unsigned-byte integer)))))

(defun %struct-census-uses (name forms)
  "How many forms (ACCESSOR VAR) with a raw-eligible slot accessor FORMS contain for the variable NAME."
  (let ((n 0))
    (labels ((walk (x)
               (when (consp x)
                 (when (and (symbolp (car x)) (consp (cdr x)) (symbolp (cadr x)) (null (cddr x))
                            (cadr x) (string= (var-name (cadr x)) name)
                            (boundp '*struct-accessor-types*)
                            (%struct-census-raw-type-p (gethash (car x) *struct-accessor-types*)))
                   (incf n))
                 (loop for y on x while (consp y) do (walk (car y))))))
      (walk forms))
    n))

(defun %struct-let-census (var-names forms mutated captured)
  (when (and (%census-enabled-p) (boundp '*struct-accessor-types*))
    (dolist (v var-names)
      (let* ((name (var-name v))
             (uses (%struct-census-uses name forms)))
        (when (plusp uses)
          (format *error-output* "census: ~A uses=~D mutated=~A captured=~A eligible=~A~%"
                  name uses
                  (and (member name mutated :test #'string=) t)
                  (and (member name captured :test #'string=) t)
                  (and (>= uses 2) (not (member name mutated :test #'string=)) t)))))))

;;; A LET* whose variable holds a structure that the LATER inits read: the raw slot array of that
;;; variable is fetched where the body begins (INFER-STRUCT-BACKING-BINDINGS), after those inits, so
;;; their reads would not use it. (let* ((b (aref v i)) (dx (- (acc-x b) ...))) ...) is the same as
;;; (let* ((b (aref v i))) (let* ((dx (- (acc-x b) ...))) ...)), and in that form the variable is
;;; bound by a LET of its own whose body holds every read.
(defun %struct-let*-split (bindings body)
  "(FIRST-BINDINGS . INNER-BODY) when the LET* (BINDINGS) BODY is worth compiling as nested LET*s
   so that a structure variable's reads in the later inits are covered by its fetch; else NIL."
  (when (and (consp bindings) (cdr bindings)
             (not (and (fboundp '%getenv) (funcall '%getenv "DOTCL_NO_STRUCT_BACKING_INFER"))))
    (let* ((n (length bindings))
           (vars (mapcar (lambda (b) (if (consp b) (car b) b)) bindings)))
      (when (and (every (lambda (v) (and v (symbolp v) (not (keywordp v)))) vars)
                 (= n (length (remove-duplicates vars :test #'eq))))
        (loop for k from 1 below n
              for v = (nth (1- k) vars)
              for later = (nthcdr k bindings)
              for later-forms = (append (mapcar (lambda (b) (if (consp b) (cdr b) nil)) later) body)
              do (let* ((uses (%struct-accesses-on (var-name v) later-forms))
                        (owner (car uses))
                        (info (and owner (not (eq owner :mixed)) (%struct-raw-backing-type owner))))
                   (when (and info
                              ;; some read is in a later init (otherwise nothing is gained)
                              (plusp (car (%struct-accesses-on-counts
                                           (var-name v) (mapcar (lambda (b) (if (consp b) (cdr b) nil)) later))))
                              (>= (count-if (lambda (i) (let ((cell (nth i (cdr info)))) (and cell (>= (car cell) 0))))
                                            (cdr uses))
                                  +struct-backing-min-accesses+)
                              (not (member (var-name v)
                                           (find-mutated-and-captured-vars later-forms (list (var-name v)))
                                           :test #'string=))
                              ;; the declarations at the head of BODY are not about the first
                              ;; bindings' variables (they would become free declarations)
                              (loop for form in body
                                    while (and (consp form) (eq (car form) 'declare))
                                    never (let ((first-vars (subseq vars 0 k)))
                                            (labels ((mentions (x) (cond ((symbolp x) (member x first-vars :test #'eq))
                                                                         ((and (consp x) (eq (car x) (quote quote))) nil)
                                                                         ((consp x) (or (mentions (car x)) (mentions (cdr x)))))))
                                              (mentions (cdr form))))))
                     (return (cons (subseq bindings 0 k)
                                   (list (list* 'let* (nthcdr k bindings) body)))))))))))


;;; A LET* binding a variable declared a typed simple array, with LATER inits of the same LET*
;;; reading it by AREF: the array's backing store is fetched where the body begins, after those
;;; inits, so their reads would go through the generic AREF. (let* ((key (slot c)) (k0 (aref key 0)))
;;; (declare (type (simple-array (unsigned-byte 64) (9)) key) ...) ...) is the same as the LET*
;;; split after KEY, and in that form KEY is bound by a LET* of its own whose body holds every read.
;;; The leading declarations of the body are shared out between the two LET*s by variable.
(defun %declare-spec-parts (spec)
  "(VALUES TYPE-OR-NIL VARS KIND) for a declaration specifier: KIND is :TYPE for (TYPE ty v...) and
   the (ty v...) shorthand, :OTHER otherwise (VARS is then the variables the specifier names, if any)."
  (cond ((not (consp spec)) (values nil nil :other))
        ((eq (car spec) 'type) (values (cadr spec) (cddr spec) :type))
        ((member (car spec) '(ignore ignorable)) (values nil (cdr spec) :other))
        ((and (symbolp (car spec))
              (member (car spec) '(fixnum bit character double-float single-float float integer
                                   unsigned-byte signed-byte)))
         (values (car spec) (cdr spec) :type))
        ((and (consp (car spec)) (symbolp (caar spec))
              (member (caar spec) '(simple-array unsigned-byte signed-byte integer mod)))
         (values (car spec) (cdr spec) :type))
        (t (values nil nil :other))))

(defun %array-let*-split (bindings body)
  "(FIRST-BINDINGS . FORMS) when the LET* (BINDINGS) BODY is worth compiling as two nested LET*s so
   that a typed-array variable's reads in the later inits are covered by its backing fetch; else NIL."
  (when (and (consp bindings) (cdr bindings)
             (every (lambda (b) (or (and b (symbolp b)) (and (consp b) (symbolp (car b)) (car b)
                                                           (listp (cdr b)) (null (cddr b)))))
                    bindings))
    (let* ((vars (mapcar (lambda (b) (if (consp b) (car b) b)) bindings))
           (decl-forms (loop for f in body while (and (consp f) (eq (car f) 'declare)) collect f))
           (rest-body (nthcdr (length decl-forms) body))
           (specs (loop for f in decl-forms append (copy-list (cdr f)))))
      (when (and decl-forms
                 (= (length vars) (length (remove-duplicates vars :test #'eq)))
                 (notany #'global-special-p vars)
                 ;; special / dynamic-extent / unknown declaration kinds stay as they are
                 (every (lambda (sp)
                          (and (consp sp)
                               (or (member (car sp) '(optimize ftype inline notinline ignore ignorable))
                                   (eq (nth-value 2 (%declare-spec-parts sp)) :type))))
                        specs))
        (loop for k from 1 below (length vars)
              for v = (nth (1- k) vars)
              for later-inits = (mapcar (lambda (b) (if (consp b) (cadr b) nil)) (nthcdr k bindings))
              do (when (and (loop for sp in specs
                                  thereis (multiple-value-bind (ty svars kind) (%declare-spec-parts sp)
                                            (and (eq kind :type) (member v svars :test #'eq)
                                                 (consp ty) (eq (car ty) 'simple-array)
                                                 (consp (cdr ty)) (not (member (cadr ty) '(t *))))))
                            (%array-aref-in-forms-p v later-inits)
                            (not (member (var-name v)
                                         (find-mutated-and-captured-vars
                                          (append later-inits rest-body) (list (var-name v)))
                                         :test #'string=)))
                   (let ((first-vars (subseq vars 0 k)) (outer '()) (inner '()))
                     (dolist (sp specs)
                       (multiple-value-bind (ty svars kind) (%declare-spec-parts sp)
                         (cond ((member (car sp) '(optimize ftype inline notinline))
                                (push sp outer) (push sp inner))
                               (t
                                (let ((fv (remove-if-not (lambda (x) (member x first-vars :test #'eq)) svars))
                                      (lv (remove-if (lambda (x) (member x first-vars :test #'eq)) svars)))
                                  (flet ((mk (vs)
                                           (if (eq kind :type)
                                               (if (eq (car sp) 'type) `(type ,ty ,@vs) `(,ty ,@vs))
                                               `(,(car sp) ,@vs))))
                                    (when fv (push (mk fv) outer))
                                    (when (or lv (null svars)) (push (mk lv) inner))))))))
                     (return
                       (cons (subseq bindings 0 k)
                             (append (and outer (list `(declare ,@(nreverse outer))))
                                     (list `(let* ,(nthcdr k bindings)
                                              ,@(and inner (list `(declare ,@(nreverse inner))))
                                              ,@rest-body))))))))))))

(defun %array-aref-in-forms-p (var forms)
  "True when FORMS contain (AREF VAR ...) or (SVREF VAR ...) for the variable VAR."
  (labels ((walk (x)
             (cond ((atom x) nil)
                   ((eq (car x) 'quote) nil)
                   ((and (member (car x) '(aref svref)) (consp (cdr x)) (eq (cadr x) var)) t)
                   (t (loop for y = x then (cdr y) while (consp y) thereis (walk (car y)))))))
    (walk forms)))

(defun %struct-accesses-on-counts (name forms)
  "(RAW-ISH-COUNT) of the accessor uses of NAME in FORMS, as a one-element list: how many of the
   accessor forms (ACCESSOR NAME) it contains."
  (list (length (cdr (%struct-accesses-on name forms)))))

(defun %malformed-let-binding (bindings)
  "The first element of BINDINGS that is not VAR or (VAR [INIT-FORM]), or NIL when each is.
   A binding list that is not a list at all is left to the compiler's own errors."
  (when (listp bindings)
    (dolist (b bindings nil)
      (when (and (consp b) (or (not (symbolp (car b))) (not (listp (cdr b))) (cddr b)))
        (return b)))))

(defun %duplicate-let-variable (bindings)
  "A variable that LET (not LET*) binds twice in BINDINGS, or NIL: the bindings are made in
   parallel, so one name cannot stand for two of them (CLHS 3.1.2.1.1)."
  (when (and (listp bindings) (null (cdr (last bindings))))
    (let ((seen nil))
      (dolist (b bindings nil)
        (let ((v (if (consp b) (car b) b)))
          (when (symbolp v)
            (when (member v seen) (return v))
            (push v seen)))))))

(defun %typed-cell-binding-p (var body)
  "True when the LET variable VAR, which is captured and assigned (so it gets a cell), is declared
   FIXNUM in BODY: its cell is a LongBox holding a raw long. Not under debug info, where cells are
   LispBox objects the debugger shows."
  (and (not *emit-source-lines*)
       (not *cross-compiling*)
       (symbolp var)
       (or (member (var-name var) (extract-fixnum-locals body) :test #'string=)
           (and (not (compiling-at-safety-3-p))
                (%declared-narrow-integer-p (%declared-type-spec body var))))
       t))

(defun %declared-narrow-integer-p (spec)
  "True when SPEC is an integer range inside 32 bits, such as (INTEGER 0 N) or (UNSIGNED-BYTE 16):
   a captured, assigned variable of such a type keeps a raw long in its cell, like a FIXNUM one."
  ;; A DEFTYPE name (ARRAY-INDEX, ARRAY-LENGTH) is read through its expansion.
  (when (and spec (symbolp spec)) (setq spec (%typexpand-for-range spec)))
  (and (consp spec)
       (let ((r (ignore-errors (declared-integer-range spec))))
         (and (consp r) (integerp (car r)) (integerp (cdr r))
              (<= (- (expt 2 32)) (car r)) (<= (cdr r) (expt 2 32))))))

(defun %string-store-to-p (tree var)
  "True when TREE holds a store into the string VAR: (SETF (SCHAR VAR ...) ...), the same for CHAR
   and AREF, or the %CHAR-SET / %SET-CHAR / %AREF-SET forms they expand to."
  (and (consp tree)
       (not (eq (car tree) (quote quote)))
       (or (and (consp (cdr tree)) (member (car tree) '(%char-set %set-char %aref-set))
                (eq (cadr tree) var))
           (and (eq (car tree) 'setf)
                (loop for (place nil) on (cdr tree) by (function cddr)
                      thereis (and (consp place) (member (car place) '(schar char aref))
                                   (consp (cdr place)) (eq (cadr place) var))))
           (loop for x on tree while (consp x) thereis (%string-store-to-p (car x) var)))))

(defun %declare-make-string-bindings (bindings body)
  "(values BINDINGS BODY) of a LET with, for each binding (V (make-string ...)) that is a simple string
   of CHARACTER (%MAKE-STRING-INIT-P), a plain lexical V no form of BODY assigns or lets a closure
   assign, BODY declares nothing about, and BODY stores into: (declare (type (simple-array character
   (*)) V)) in front of BODY, which is then true for as long as V lives and lets the stores go to
   V's hoisted char[] buffer like those into a declared string, and the init made char[]-backed
   (%MAKE-STRING-CHARS) so that buffer exists from the start. Both unchanged when there is none.
   An init written (THE SPEC (MAKE-STRING ...)) with SPEC a simple string of CHARACTER is the same
   thing: MAKE-STRING of a character string always answers one, so the THE is dropped for it."
  (setf bindings
        (mapcar (lambda (b)
                  (if (and (consp b) (consp (cdr b)) (null (cddr b))
                           (consp (cadr b)) (eq (car (cadr b)) 'the) (consp (cdr (cadr b)))
                           (consp (cddr (cadr b))) (null (cdddr (cadr b)))
                           (not (local-function-entry 'the))
                           (%simple-string-backing-kind (cadr (cadr b)))
                           (%make-string-init-p (caddr (cadr b))))
                      (list (car b) (caddr (cadr b)))
                      b))
                bindings))
  (let ((names (let ((own (loop for f in body
                                while (and (consp f) (eq (car f) (quote declare)))
                                append (loop for d in (cdr f)
                                             when (and (consp d) (eq (car d) (quote type))
                                                       (%simple-string-backing-kind (cadr d)))
                                               append (copy-list (cddr d))))))
                 ;; A store makes the string worth a buffer; so does the declaration of the variable itself, which
                 ;; hoists the buffer for its reads too and takes the slow arm of the whole function when the string
                 ;; has none (a source string that is only read).
                 (loop for b in bindings
                       when (and (consp b) (symbolp (car b)) (car b) (consp (cdr b)) (null (cddr b))
                                 (not (special-var-p (car b)))
                                 (%make-string-init-p (cadr b))
                                 (or (%string-store-to-p body (car b)) (member (car b) own)))
                         collect (car b)))))
    (if (null names)
        (values bindings body)
        (let* ((mutated (find-mutated-and-captured-vars body (mapcar (function var-name) names)))
               (declared (loop for f in body
                               while (and (consp f) (eq (car f) (quote declare)))
                               append (loop for d in (cdr f)
                                            when (consp d) append (copy-list (cdr d)))))
               ;; A variable the body declares a simple string of CHARACTER itself (a (SIMPLE-ARRAY CHARACTER (*))
               ;; or SIMPLE-STRING declaration) gets the char[]-backed init too: the generic MAKE-STRING call's
               ;; result has no buffer to hoist, so every store of the loop took the slow SetCharCode (4x slower than
               ;; the same loop with no declaration). Only the init changes for it; the declaration is its own.
               (self-declared (loop for f in body
                                    while (and (consp f) (eq (car f) (quote declare)))
                                    append (loop for d in (cdr f)
                                                 when (and (consp d) (eq (car d) (quote type))
                                                           (%simple-string-backing-kind (cadr d)))
                                                   append (copy-list (cddr d)))))
               (undeclared (remove-if (lambda (v) (or (member (var-name v) mutated :test (function string=))
                                                      (member v declared)))
                                      names))
               (vars (append undeclared
                             (remove-if (lambda (v) (member (var-name v) mutated :test (function string=)))
                                        (intersection names self-declared)))))
          (if (null vars)
              (values bindings body)
              (values (mapcar (lambda (b)
                                (if (and (consp b) (member (car b) vars))
                                    (list (car b) (%make-string-chars-form (cadr b)))
                                    b))
                              bindings)
                      (if undeclared
                          (cons `(declare (type (simple-array character (*)) ,@undeclared)) body)
                          body)))))))

(defvar *u64-let-infer-off* nil)

(defun %u64-typed-use-head-p (head)
  "True for the operators whose operands the 64-bit / fixnum lane takes as raw words: an occurrence of a
   u64 variable as a direct operand of one of them makes no box."
  (and (symbolp head)
       (member head '(+ - * 1+ 1- logand logior logxor lognot ash ldb logbitp integer-length logcount
                      < > <= >= = /= zerop))
       (not (local-function-entry head)) (not (macrolet-shadowed-p head))
       t))

(defun %u64-tree-mentions-p (var tree)
  (cond ((eq tree var) t)
        ((and (consp tree) (eq (car tree) (quote quote))) nil)
        ((consp tree) (or (%u64-tree-mentions-p var (car tree)) (%u64-tree-mentions-p var (cdr tree))))
        (t nil)))

(defun %inline-u64-param-p (op position)
  "True when OP is a function proclaimed INLINE (with its definition recorded) whose required parameter at
   POSITION (from 0) is declared (UNSIGNED-BYTE 64) at the head of its body: an argument written there
   is bound to a raw word, so a u64 variable passed as it is not boxed."
  (let ((def (and (symbolp op) op (not (local-function-entry op)) (not (macrolet-shadowed-p op))
                  (gethash op *inline-defs*))))
    (and def (listp (car def))
         (let ((p (nth position (car def))))
           (and p (symbolp p) (not (member p lambda-list-keywords))
                (loop for f in (cdr def)
                      while (and (consp f) (eq (car f) 'declare))
                      thereis (loop for d in (cdr f)
                                    thereis (and (consp d) (eq (car d) 'type) (consp (cdr d))
                                                 (%u64-declared-type-p (cadr d))
                                                 (member p (cddr d))))))))))

(defun %u64-uses-typed-only-p (var forms)
  "True when every occurrence of VAR in FORMS is a direct operand of a typed operator
   (%U64-TYPED-USE-HEAD-P), after the macros in the way are expanded. A bare occurrence anywhere else (an
   argument of an ordinary call, a returned or stored value, a binding's init, a closure's capture) makes
   it NIL: a raw word slot would be boxed at each of those."
  (labels ((ok (x depth)
             (cond ((> depth 80) nil)
                   ((eq x var) nil)
                   ((atom x) t)
                   ((member (car x) '(quote declare)) t)
                   ((member (car x) '(function lambda)) (not (%u64-tree-mentions-p var x)))
                   ((%u64-typed-use-head-p (car x))
                    (loop for tail = (cdr x) then (cdr tail)
                          while (consp tail)
                          always (or (eq (car tail) var) (ok (car tail) (1+ depth)))))
                   ((and (member (car x) '(let let*)) (consp (cdr x)) (listp (cadr x))
                         (not (local-function-entry (car x))) (not (macrolet-shadowed-p (car x)))
                         (loop for b in (cadr x) always (or (symbolp b) (and (consp b) (symbolp (car b)) (listp (cdr b)) (null (cddr b))))))
                    ;; (LET ((P VAR)) (DECLARE (TYPE (UNSIGNED-BYTE 64) P)) ...): what an inline call of a function
                    ;; with such a parameter is made into; P holds the word, VAR is not boxed for it
                    (let ((declared (loop for f in (cddr x)
                                          while (and (consp f) (eq (car f) 'declare))
                                          append (loop for d in (cdr f)
                                                       when (and (consp d) (eq (car d) 'type) (consp (cdr d))
                                                                 (%u64-declared-type-p (cadr d)))
                                                         append (copy-list (cddr d))))))
                      (and (loop for b in (cadr x)
                                 always (cond ((atom b) t)
                                              ((eq (cadr b) var) (and (member (car b) declared) t))
                                              (t (ok (cadr b) (1+ depth)))))
                           (loop for f in (cddr x) always (ok f (1+ depth))))))
                   ((and (symbolp (car x)) (car x) (not (macro-function (car x)))
                         (gethash (car x) *inline-defs*) (listp (cdr x)) (null (cdr (last x))))
                    (loop for tail = (cdr x) then (cdr tail)
                          for i from 0
                          while (consp tail)
                          always (if (eq (car tail) var)
                                     (%inline-u64-param-p (car x) i)
                                     (ok (car tail) (1+ depth)))))
                   ((and (symbolp (car x)) (car x) (not (local-function-entry (car x)))
                         (find-macro-expander (car x)))
                    (let ((e (ignore-errors (funcall (find-macro-expander (car x)) x))))
                      (and e (not (eq e x)) (ok e (1+ depth)))))
                   (t (loop for tail = x then (cdr tail)
                            while (consp tail)
                            always (ok (car tail) (1+ depth)))))))
    (every (lambda (f) (ok f 0)) forms)))

(defun %u64-init-bound (init)
  "The largest value the u64 word expression INIT can take, when the 64-bit lane's plan of it shows a
   bound below 2^62 (a right shift of a word, a mask), else NIL."
  (ignore-errors
   (let* ((expr (fold-typed-operand init))
          (*u64-leaves* nil)
          (plan (and (consp expr) (u64-plan-compound expr :mod)))
          (b (and plan (not (eq (car plan) :leaf)) (%u64-plan-bound plan))))
     (and b (< b (ash 1 62)) b))))

(defun %declare-u64-word-bindings (bindings body)
  "(values BINDINGS BODY) of a LET / LET* with, for each binding (V init) whose INIT is always an integer in
   [0, 2^64) but not a fixnum (%U64-WORD-OPERAND-P: a LOGAND / LDB with a u64 mask, an unsigned-byte 64
   element or local), for a plain lexical V that no form of BODY assigns or lets a closure assign and that BODY
   declares nothing about: (declare (type (unsigned-byte 64) V)) in front of BODY, the declaration the
   variable would have if written. Its slot is then a raw word instead of an object boxed as a bignum."
  (if (or *cross-compiling* *u64-let-infer-off*)
      (values bindings body)
      (let* ((word-p (lambda (b)
                      (and (consp b) (symbolp (car b)) (car b) (consp (cdr b)) (null (cddr b))
                           (not (special-var-p (car b)))
                           (not (keywordp (car b)))
                           (%u64-word-operand-p (cadr b)))))
              ;; a name with at least one init that can be 2^62 or more
              (names (loop for b in bindings
                           when (and (funcall word-p b)
                                     (not (integerp (fold-typed-operand (cadr b))))
                                     (not (fixnum-typed-p (cadr b)))
                                     (%u64-wide-word-init-p (cadr b)))
                             collect (car b))))
        (if (null names)
            (values bindings body)
            (let* ((mutated (find-mutated-and-captured-vars body (mapcar (function var-name) names)))
                   (declared (loop for f in body
                                   while (and (consp f) (eq (car f) (quote declare)))
                                   append (loop for d in (cdr f)
                                                when (consp d) append (copy-list (cdr d)))))
                   (vars (remove-duplicates
                          (remove-if (lambda (v) (or (member (var-name v) mutated :test (function string=))
                                                     (member v declared)
                                                     (not (%u64-uses-typed-only-p
                                                           v (append (loop for b in bindings when (consp b) collect (cadr b)) body)))
                                                     ;; the same name bound again to something else
                                                     (find-if (lambda (b) (and (consp b) (eq (car b) v) (not (funcall word-p b))))
                                                              bindings)))
                                     names))))
              (if (null vars)
                  (values bindings body)
                  (values bindings
                          (cons `(declare ,@(loop for v in vars
                                                  for bd = (let ((bs (loop for b in bindings
                                                                           when (and (consp b) (eq (car b) v))
                                                                             collect (%u64-init-bound (cadr b)))))
                                                             (and bs (every #'identity bs) (reduce #'max bs)))
                                                  collect (if bd
                                                              `(type (integer 0 ,bd) ,v)
                                                              `(type (unsigned-byte 64) ,v))))
                                body))))))))

(defun %make-string-chars-form (init)
  "(MAKE-STRING N [:INITIAL-ELEMENT C] ...), a %MAKE-STRING-INIT-P form, as (%MAKE-STRING-CHARS N C)."
  (let ((c (getf (cddr init) :initial-element)))
    (list '%make-string-chars (cadr init) c)))

(defun %alias-occurrences (form var)
  "Two values for the tree FORM: how many times the symbol VAR occurs in it, and how many of
   those are the function position of a (FUNCALL VAR ...) call or the variable of a harmless
   declaration (TYPE FUNCTION VAR), (IGNORABLE VAR), (IGNORE VAR), (DYNAMIC-EXTENT VAR))."
  (let ((all 0) (ok 0))
    (labels ((walk (x)
               (cond ((eq x var) (incf all))
                     ((atom x))
                     ;; a quoted constant is data, not a use of VAR; it may also be circular (a macro can expand to one)
                     ((eq (car x) 'quote))
                     ((and (eq (car x) 'funcall) (consp (cdr x)) (eq (cadr x) var))
                      (incf all) (incf ok)
                      (mapc #'walk (cddr x)))
                     ((and (eq (car x) '%check-arg-decl) (consp (cdr x)) (eq (cadr x) var))
                      ;; the check a (DECLARE (TYPE FUNCTION VAR)) leaves: VAR is the function
                      (incf all) (incf ok))
                     ((eq (car x) 'declare)
                      (dolist (spec (cdr x))
                        (cond ((and (consp spec) (member (car spec) '(ignorable ignore dynamic-extent))
                                    (member var spec))
                               (let ((n (count var spec))) (incf all n) (incf ok n)))
                              ((and (consp spec) (eq (car spec) 'type) (equal (cadr spec) 'function)
                                    (member var (cddr spec)))
                               (let ((n (count var (cddr spec)))) (incf all n) (incf ok n))
                               (dolist (e (cddr spec)) (unless (eq e var) (walk e))))
                              (t (walk spec)))))
                     (t (loop for c on x
                              do (walk (car c))
                                 (when (and (cdr c) (atom (cdr c))) (walk (cdr c))))))))
      (walk form))
    (values all ok)))

(defun %binds-function-name-p (form name)
  "True when the tree FORM has an FLET / LABELS / MACROLET that binds the function NAME."
  (labels ((walk (x)
             (and (consp x)
                  (not (eq (car x) (quote quote)))
                  (or (and (member (car x) '(flet labels macrolet)) (consp (cdr x)) (listp (cadr x))
                           (some (lambda (b) (and (consp b) (eq (car b) name))) (cadr x)))
                      (loop for c on x thereis (walk (car c)))))))
    (walk form)))

(defun %resolve-function-alias-calls (bindings body)
  "BODY with (FUNCALL V ARG...) rewritten to (FUNCALL #'F ARG...) for each binding (V #'F) of
   BINDINGS where F is a local function in scope and V is used only as that function position
   (so it is never assigned, closed over as a value, or rebound): the call is then a direct
   local call, whose fixnum arguments need no box. Else BODY itself."
  (let ((result body))
    (dolist (b bindings)
      (when (and (consp b) (symbolp (car b)) (car b) (consp (cdr b)) (null (cddr b))
                 (consp (cadr b)) (eq (car (cadr b)) 'function)
                 (consp (cdr (cadr b))) (null (cddr (cadr b)))
                 (symbolp (cadr (cadr b))) (cadr (cadr b))
                 (local-function-entry (cadr (cadr b)))
                 (not (macrolet-shadowed-p (cadr (cadr b))))
                 (not (member 'funcall *notinline-functions* :test #'equal))
                 (not (local-function-entry 'funcall))
                 (not (%binds-function-name-p result (cadr (cadr b)))))
        (let ((var (car b)) (fname (cadr (cadr b))))
          (multiple-value-bind (all ok) (%alias-occurrences result var)
            (when (and (plusp ok) (= all ok)
                       (not (member var (list t nil)))
                       (not (special-var-p var)))
              (setq result
                    (labels ((rw (x)
                               (cond ((atom x) x)
                                     ((member (car x) '(declare quote)) x)
                                     ((and (eq (car x) 'funcall) (consp (cdr x)) (eq (cadr x) var))
                                      (list* 'funcall (list 'function fname) (mapcar #'rw (cddr x))))
                                     ((null (cdr (last x))) (let ((r (mapcar #'rw x))) (if (every #'eq r x) x r)))
                                     (t x))))
                      (rw result))))))))
    result))


(defun %lambda-init-form (init)
  "The (LAMBDA PARAMS . BODY) form INIT is, written as LAMBDA, #'(LAMBDA ...) or (FUNCTION (LAMBDA ...)), else NIL."
  (cond ((and (consp init) (eq (car init) 'lambda) (consp (cdr init)) (listp (cadr init))) init)
        ((and (consp init) (eq (car init) 'function) (consp (cdr init)) (null (cddr init))
              (consp (cadr init)) (eq (car (cadr init)) 'lambda)
              (consp (cdr (cadr init))) (listp (cadr (cadr init))))
         (cadr init))))

(defun %quoted-mention-p (forms var)
  "True when a quoted constant in FORMS holds the symbol VAR: a macro that quotes its argument form
   would show the call after it is rewritten."
  (let ((seen (make-hash-table :test 'eq)))
    (labels ((walk (x)
               (and (consp x)
                    (not (gethash x seen))
                    (setf (gethash x seen) t)
                    (if (eq (car x) 'quote)
                        (%tree-mentions-p (cdr x) (list var))
                        (or (walk (car x)) (walk (cdr x)))))))
      (walk forms))))

(defun %defines-local-macros-p (tree)
  "True when TREE holds a MACROLET or SYMBOL-MACROLET form: what it expands to is not known before the
   form is compiled."
  (let ((seen (make-hash-table :test 'eq)))
    (labels ((walk (x)
               (and (consp x)
                    (not (eq (car x) 'quote))
                    (not (gethash x seen))
                    (setf (gethash x seen) t)
                    (or (member (car x) '(macrolet symbol-macrolet))
                        (walk (car x))
                        (walk (cdr x))))))
      (and (walk tree) t))))

(defun %lambda-var-visible-p (var body)
  "True when every use of the variable VAR in the forms of BODY, after the macros in them are expanded, is the
   function position of a (FUNCALL VAR ...) call, and the expansion shows VAR exactly as many times as the written
   forms do: a macro that names VAR in its expansion only (an anaphoric one), or uses it as a value, or repeats a
   form that mentions it, makes the answer NIL, as does an expansion that fails. Then the binding stays a
   variable. The declarations at the top of BODY are not looked at (the caller has checked them)."
  (handler-case
      (let* ((env (%lexical-macro-environment))
             (forms (loop for f in body unless (and (consp f) (eq (car f) 'declare)) collect f))
             (expanded (mapcar (lambda (f) (%macroexpand-all f env)) forms)))
        (multiple-value-bind (written-all written-ok) (%alias-occurrences forms var)
          (declare (ignore written-ok))
          (multiple-value-bind (all ok) (%alias-occurrences expanded var)
            (and (= all ok) (= all written-all)
                 (not (%quoted-mention-p expanded var))))))
    (error () nil)))

(defun %lambda-bindings-to-flet (bindings body sequential-p)
  "Two values, BINDINGS and BODY, with every binding (V (LAMBDA ...)) of BINDINGS whose variable V BODY uses
   only as the function position of (FUNCALL V ...) turned into a local function: the binding is dropped, BODY is
   wrapped in an FLET of the lambda, and each (FUNCALL V ARG...) becomes a call of it. A call through a variable
   built a closure and went through a function lookup and a generic invoke on every call; a local function is a
   direct call, and the closure is only built if something else needs it. V must not be special, and no other
   binding of the same LET may be named in the lambda (the FLET sits inside the LET, where the siblings are
   visible, and the lambda must not see them). Returns the arguments unchanged when nothing qualifies."
  (if (or (member 'funcall *notinline-functions* :test #'equal)
          (local-function-entry 'funcall)
          (not (listp bindings))
          ;; A special declaration of the body does not reach the init forms. As a local function of
          ;; the FLET the lambda would be inside it and read the dynamic binding.
          (loop for f in body
                while (or (stringp f) (and (consp f) (eq (car f) 'declare)))
                thereis (and (consp f) (assoc 'special (cdr f)) t)))
      (values bindings body)
      (let ((defs '()) (new-bindings '()) (rewritten body))
        (dolist (b bindings)
          (let ((lam (and (consp b) (symbolp (car b)) (car b) (consp (cdr b)) (null (cddr b))
                          (%lambda-init-form (cadr b)))))
            (if (and lam
                     (not (member (car b) (list t nil)))
                     (not (special-var-p (car b)))
                     (not (constantp (car b)))
                     ;; a macro or symbol macro in the lambda can read a name the body binds again
                     ;; around a call
                     (not (%let-subst-hidden-reads-p (cdr lam)))
                     (not (%defines-local-macros-p (cdr lam)))
                     ;; a second binding of the name is the variable the body sees
                     (= 1 (count (car b) bindings :key (lambda (o) (if (consp o) (car o) o))))
                     ;; and a later init of a LET* can read V through a macro
                     (notany (lambda (o)
                               (and sequential-p (consp o) (%let-subst-hidden-reads-p (cdr o))))
                             (cdr (member b bindings :test #'eq)))
                     (let ((siblings (loop for o in bindings
                                           for v = (if (consp o) (car o) o)
                                           unless (eq o b) collect v)))
                       (notany (lambda (s) (%tree-mentions-p lam (list s))) siblings))
                     ;; a later init of a LET* that mentions V (a call of it, say) is outside BODY, where the
                     ;; rewrite is made: the binding stays
                     (notany (lambda (o) (and (consp o) (not (eq o b)) (%tree-mentions-p (cdr o) (list (car b)))))
                             bindings)
                     (multiple-value-bind (all ok) (%alias-occurrences rewritten (car b))
                       (and (plusp ok) (= all ok)
                            (%lambda-var-visible-p (car b) rewritten))))
                (let* ((var (car b))
                       (fname (make-symbol (concatenate 'string "LET-LAMBDA-" (symbol-name var)))))
                  (push (list* fname (cadr lam) (cddr lam)) defs)
                  (setq rewritten
                        (labels ((rw (x)
                                   (cond ((atom x) x)
                                         ((eq (car x) 'quote) x)
                                         ((eq (car x) 'declare)
                                          (cons 'declare
                                                (loop for spec in (cdr x)
                                                      for kept = (if (and (consp spec) (member (car spec) '(ignorable ignore dynamic-extent type))
                                                                          (member var spec))
                                                                     (let ((rest (remove var spec)))
                                                                       (if (member (car spec) '(type)) (and (cddr rest) rest) (and (cdr rest) rest)))
                                                                     spec)
                                                      when kept collect kept)))
                                         ((and (eq (car x) '%check-arg-decl) (consp (cdr x)) (eq (cadr x) var))
                                          nil)
                                         ((and (eq (car x) 'funcall) (consp (cdr x)) (eq (cadr x) var))
                                          (cons fname (mapcar #'rw (cddr x))))
                                         ((null (cdr (last x))) (mapcar #'rw x))
                                         (t x))))
                          (mapcar #'rw rewritten))))
                (push b new-bindings))))
        (if (null defs)
            (values bindings body)
            (let* ((decls (loop for f in rewritten
                                while (and (consp f) (eq (car f) 'declare))
                                collect f))
                   (forms (nthcdr (length decls) rewritten)))
              (values (nreverse new-bindings)
                      (append decls (list `(flet ,(nreverse defs) ,@forms)))))))))

(defun compile-let (bindings body sequential-p &optional boolean-tail)
  "Compile (let/let* ...), wrapping the result in a debug scope so its lexical
   locals are named only within this binding form. Nested lets nest their scopes,
   giving the debugger correct shadowing (a method-wide scope can't disambiguate
   two same-named vars). No-op wrapper when debug info is off."
  (let ((split (and sequential-p (or (%struct-let*-split bindings body)
                                     (%array-let*-split bindings body)))))
    (when split
      (return-from compile-let
        (compile-let (car split) (cdr split) t boolean-tail))))
  (unless sequential-p
    (multiple-value-setq (bindings body) (%declare-make-string-bindings bindings body)))
  (multiple-value-setq (bindings body) (%declare-u64-word-bindings bindings body))
  (setq body (%resolve-function-alias-calls bindings body))
  (multiple-value-setq (bindings body) (%lambda-bindings-to-flet bindings body sequential-p))
  (let ((result (let ((*function-safety* (or (body-declared-safety body) *function-safety*)))
                  (%compile-let bindings body sequential-p boolean-tail))))
    (if *emit-source-lines*
        `((:scope-begin) ,@result (:scope-end))
        result)))

(defun step-let*-type-locals (name fx chr dbl sgl dec)
  "Advance the five name-keyed type tables past one LET* binding of NAME.

   FX / CHR / DBL / SGL / DEC are the names this LET*'s body declares FIXNUM,
   CHARACTER, DOUBLE-FLOAT, SINGLE-FLOAT and DECIMAL. A SPECIAL binding passes
   NIL for all five: it introduces a dynamic binding, which carries no lexical
   type declaration, and the name must stop resolving to any outer lexical entry.

   The tables are special variables, so assigning them here is seen by the LET*
   loop that rebound them -- which is the point: each binding has to be visible
   to the inits that follow it, and nothing beyond this LET*."
  (setf *fixnum-locals*       (type-locals-after-binding name fx *fixnum-locals*)
        *character-locals*    (type-locals-after-binding name chr *character-locals*)
        *double-float-locals* (type-locals-after-binding name dbl *double-float-locals*)
        *single-float-locals* (type-locals-after-binding name sgl *single-float-locals*)
        *decimal-locals*      (type-locals-after-binding name dec *decimal-locals*))
  nil)

(defun %mv-clean-init-p (form)
  "True when evaluating FORM cannot leave values in the channel."
  (cond ((atom form) t)
        ((member (car form) '(quote function)) t)
        ((eq (car form) 'the) (%mv-clean-init-p (third form)))
        ;; Read from the fasl's slot by a builtin, or a literal.
        ((eq (car form) 'load-time-value)
         (or *ltv-eval-now* (%ltv-constant-symbol-p (cadr form))
             (and *current-module-id* *ltv-hoisted* t)))
        (t nil)))

(defun %instrs-reset-first-p (instrs)
  "True when INSTRS empty the channel before any branch, label or return."
  (dolist (ins instrs nil)
    (when (consp ins)
      (cond ((equal ins '(:call "MultipleValues.Reset")) (return t))
            ((member (car ins) '(:label :br :brtrue :brfalse :beq :bne-un :blt :ble
                                 :bgt :bge :blt-un :ble-un :bgt-un :bge-un :leave
                                 :ret :throw :switch :begin-exception-block :go-local))
             (return nil))))))

(defun compile-let-body-instrs (real-body body binding-info let-bound-names
                                needs-boxing mutated special-syms declared-specials
                                &optional boolean-tail sequential-p)
  "%COMPILE-LET-BODY-INSTRS, preceded by MultipleValues.Reset when the LET's
   values are read, an init may have left values in the channel, and the body
   does not empty the channel before it can produce a value."
  (let ((instrs (%compile-let-body-instrs real-body body binding-info let-bound-names
                                          needs-boxing mutated special-syms
                                          declared-specials boolean-tail sequential-p)))
    (if (and (or *in-tail-position* *in-mv-context*)
             (null boolean-tail)
             (notevery (lambda (b) (%mv-clean-init-p (second b))) binding-info)
             (not (%instrs-reset-first-p instrs)))
        (cons '(:call "MultipleValues.Reset") instrs)
        instrs)))

(defun %let-body-scope-values (body binding-info let-bound-names needs-boxing
                                mutated special-syms declared-specials sequential-p)
  "The values %COMPILE-LET-BODY-INSTRS binds *IN-TRY-BLOCK*,
   *LEXICAL-DECL-FRAMES*, *FIXNUM-LOCALS*, *CHARACTER-LOCALS*, *CSTATE*,
   *DOUBLE-FLOAT-LOCALS*, *SINGLE-FLOAT-LOCALS* and *DECIMAL-LOCALS* to, in that
   order, computed in a frame of their own so that its temporaries are gone
   while the body compiles."
  (list (or *in-try-block* special-syms)
        (%push-decl-frame :let binding-info body)
        (append (extract-fixnum-locals body)
                 (drop-shadowed-type-locals let-bound-names *fixnum-locals*))
        (append (extract-character-locals body)
                 (drop-shadowed-type-locals let-bound-names *character-locals*))
        (let* ((specs (append (extract-array-spec-locals body)
                               (infer-array-spec-bindings binding-info mutated sequential-p)))
                (numeric (append
                          (extract-numeric-array-locals body)
                          (infer-numeric-array-bindings
                           binding-info mutated (cstate-numeric-array-locals)
                           sequential-p)))
                (cs (cstate-with *cstate*
                     +cs-small-int-locals+
                     (append (rekey-by-binding
                              (extract-small-int-locals body)
                              binding-info)
                             (infer-small-int-bindings
                              binding-info needs-boxing mutated)
                             (cstate-small-int-locals))
                     +cs-array-spec-locals+
                     (append specs (cstate-array-spec-locals))
                     +cs-numeric-array-locals+
                     (append numeric (%spec-numeric-entries specs numeric))
                     +cs-dotnet-typed-locals+
                     (infer-dotnet-typed-bindings
                      binding-info mutated (cstate-dotnet-typed-locals))
                     +cs-proven-type-locals+
                     (append (loop for b in binding-info
                                   for e = (assoc (fourth b) *let-proven-type-inits*
                                                  :test #'equal)
                                   when (and e (not (third b))
                                             (not (member (var-name (first b)) mutated
                                                          :test #'string=)))
                                     collect e)
                             (cstate-proven-type-locals))
                     +cs-float-range-locals+
                     (append (rekey-by-binding
                              (extract-float-range-locals body)
                              binding-info)
                             (infer-float-range-bindings
                              binding-info needs-boxing mutated)
                             (cstate-float-range-locals)))))
           (if declared-specials
               (cstate-with cs +cs-locals+
                            (remove-locals-shadowed-by declared-specials
                                                       (cstate-locals)))
               cs))
        (append (extract-double-float-locals body)
                 (drop-shadowed-type-locals let-bound-names *double-float-locals*))
        (append (extract-single-float-locals body)
                 (drop-shadowed-type-locals let-bound-names *single-float-locals*))
        (append (extract-decimal-locals body)
                 (drop-shadowed-type-locals let-bound-names *decimal-locals*))))

(defun %compile-let-body-instrs (real-body body binding-info let-bound-names
                                needs-boxing mutated special-syms declared-specials
                                &optional boolean-tail sequential-p)
  "Compile REAL-BODY in the scope a LET/LET* body sees, and return its
   instruction list. Establishes the body's own type declarations (name-keyed
   tables shadow-filtered by LET-BOUND-NAMES, slot-keyed tables rekeyed via
   BINDING-INFO), the inferred native/typed bindings, and the try-region flag
   when SPECIAL-SYMS forces a try/finally. DECLARED-SPECIALS non-NIL additionally
   drops those declared-special variables from the locals table (the sequential
   branch defers that removal to here; the parallel branch has already done it).
   Shared by both %COMPILE-LET branches; the scope rules of a LET body have
   one definition.

   A binding declared with a SIMPLE-* array type gets its check here, ahead of
   REAL-BODY (see INSERT-SIMPLE-DECL-CHECKS). Not for an empty body: the check
   is a statement, and there is no value form for it to precede."
  (when real-body
    (let ((checks (simple-decl-check-forms body let-bound-names)))
      (when checks (setq real-body (append checks real-body))))
    (let ((decls (loop for f in body while (and (consp f) (eq (car f) 'declare)) collect f)))
      (when decls
        (let* ((required (loop for b in binding-info unless (third b) collect (first b)))
               (wrapped (%scope-assigned-array-params (append decls real-body) required)))
          (setq real-body (nthcdr (length decls) wrapped))))))
  (let* ((vals (%let-body-scope-values body binding-info let-bound-names needs-boxing
                                       mutated special-syms declared-specials
                                       sequential-p))
         (*in-try-block* (pop vals))
         (*lexical-decl-frames* (pop vals))
         (*fixnum-locals* (pop vals))
         (*character-locals* (pop vals))
         (*cstate* (pop vals))
         (*double-float-locals* (pop vals))
         (*single-float-locals* (pop vals))
         (*decimal-locals* (pop vals)))
    ;; Hoisted element buffers are established here rather than by the caller:
    ;; this is the first point where the LET's own variables resolve, and the
    ;; prologue has to run after the bindings are in their slots, which is
    ;; exactly the head of the body. An inherited entry for a name this LET
    ;; rebinds is rejected by the key check in ARRAY-BACKING-ENTRY, the same way
    ;; the numeric-array table handles a shadow.
    (multiple-value-bind (backing aliases)
        (%alias-array-backing-bindings
         (let* ((declared (extract-array-backing-locals body))
                (bits (extract-bit-backing-locals body)))
           (append declared
                   (infer-array-backing-bindings
                    binding-info mutated body declared)
                   (%mark-made-bit-entries bits binding-info)
                   (remove-if (lambda (e) (find (first e) bits :key (function first) :test (function string=)))
                              (infer-bit-backing-bindings binding-info mutated body))))
         binding-info mutated body)
    (%note-literal-string-bindings binding-info mutated needs-boxing body)
    (let* ((sbacking (let ((declared (extract-struct-backing-locals body)))
                       (append declared
                               (infer-struct-backing-bindings binding-info mutated body declared))))
           (saliases (remove-if (lambda (a) (find (first a) sbacking :key #'first :test #'string=))
                                (%alias-struct-backing-bindings binding-info mutated body)))
           (emit-body (cond ((eq boolean-tail :long)
                             (lambda () (compile-progn-long-tail real-body)))
                            ;; A function: it compiles the body itself (the body
                            ;; of a typed entry, see COMPILE-TYPED-TAIL).
                            ((functionp boolean-tail)
                             (lambda () (funcall boolean-tail real-body)))
                            (boolean-tail
                             (lambda () (compile-progn-boolean-tail
                                         real-body (car boolean-tail) (cdr boolean-tail))))
                            (t (lambda () (compile-progn real-body))))))
      (if (and (null backing) (null aliases) (null sbacking) (null saliases))
          (funcall emit-body)
          (let* ((*cstate* (if (or backing aliases)
                               (cstate-with *cstate* +cs-array-backing-locals+
                                            (append backing aliases
                                                    (cstate-array-backing-locals)))
                               *cstate*))
                 (*cstate* (if (or sbacking saliases)
                               (cstate-with *cstate* +cs-struct-backing-locals+
                                            (append sbacking saliases
                                                    (cstate-struct-backing-locals)))
                               *cstate*)))
            ;; An alias was fetched where its source was bound: only BACKING
            ;; gets a prologue, and the unswitch tests both (an alias of a
            ;; buffer an enclosing unswitch already tested costs one more
            ;; test of the same local, outside the loop).
            (append (array-backing-prologue backing)
                    (struct-backing-prologue sbacking)
                    (unswitch-array-backing (remove-if #'%raw-array-entry-p
                                                       (append backing aliases))
                                            real-body emit-body
                                            ;; An entry guarded at its access is not the same array for the
                                            ;; whole loop: no test at the head can stand for it.
                                            (remove-if (function struct-backing-assigned) sbacking)))))))))

(defvar *let-backing-sources* '()
  "Alist (BINDING-KEY . ENTRY) for the LET being compiled: the bindings whose
   init is a plain reference to a local with a hoisted element buffer, and that
   local's CSTATE-ARRAY-BACKING-LOCALS entry. Computed by %COMPILE-LET before
   the LET's own names are in scope. Keyed by the binding's fresh slot symbol,
   so an entry is never mistaken for another LET's.")

(defun %let-backing-sources (binding-info sequential-p)
  "*LET-BACKING-SOURCES* for BINDING-INFO, in the enclosing scope. In a LET* an
   init that names an earlier sibling refers to that sibling, whose buffer is
   not hoisted yet: such a binding gets no entry."
  (let ((result '()) (seen '()))
    (dolist (b binding-info)
      (let* ((init (second b))
             (c (and (not (third b)) (%init-constant-array init))))
        (cond (c
               (let ((src (%collected-constant-backing c)))
                 (when src (push (cons (fourth b) src) result))))
              ((or (third b)
                   (not (symbolp init))
                   (and sequential-p
                        (member (var-name init) seen :test #'string=))))
              (t
               (let ((src (%array-backing-source init)))
                 (when src (push (cons (fourth b) src) result)))
               (let ((src (%struct-backing-source init)))
                 (when src (push (cons (cons :struct (fourth b)) src) result))))))
      (push (var-name (first b)) seen))
    result))

(defun %struct-backing-source (init)
  "When INIT is a plain reference to a local whose structure's raw slot array is
   hoisted in the enclosing scope, that local's CSTATE-STRUCT-BACKING-LOCALS entry;
   else NIL. Asked in the scope INIT is evaluated in (see %ARRAY-BACKING-SOURCE)."
  (and (symbolp init)
       init
       (not (constantp init))
       (boundp '*cstate*)
       (let ((e (assoc (var-name init) (cstate-struct-backing-locals)
                       :test #'string=)))
         (and e
              (eq (lookup-local init) (second e))
              (not (boxed-var-p init))
              e))))

(defun %declared-type-spec (body var)
  "The type a leading declaration of BODY gives VAR, or :NONE."
  (dolist (form body :none)
    (unless (and (consp form) (eq (car form) 'declare)) (return :none))
    (dolist (d (cdr form))
      (when (consp d)
        (let* ((typed (eq (car d) 'type))
               (spec (if typed (cadr d) (car d)))
               (vars (if typed (cddr d) (cdr d))))
          (when (and (not (member (car d) '(ignore ignorable dynamic-extent inline notinline
                                            optimize ftype special)))
                     (member var vars :test #'eq))
            (return-from %declared-type-spec spec)))))))

(defun %alias-struct-backing-bindings (binding-info mutated body)
  "CSTATE-STRUCT-BACKING-LOCALS entries for the bindings of this LET that copy a
   local whose structure's raw slot array is already hoisted: the same instance under
   another name, so the same array. That is the shape an INLINE call takes (its
   expansion binds each parameter to the argument), and without this each expansion
   checked the layout again at every slot access. The binding must be assigned
   nowhere (MUTATED), not boxed, and either undeclared or declared the structure the
   source was."
  (let ((aliases '()))
    (dolist (b binding-info)
      (let ((var (first b)))
        (unless (or (third b)
                    (member (var-name var) mutated :test #'string=)
                    (not (eq (lookup-local var) (fourth b)))
                    (boxed-var-p var))
          (let ((src (cdr (find-if (lambda (e) (and (consp (car e)) (eq (caar e) :struct)
                                                    (eq (cdar e) (fourth b))))
                                   *let-backing-sources*)))
                (decl (%declared-type-spec body var)))
            (when (and src (or (eq decl :none) (eq decl (fourth src)))
                       ;; The source is a variable the body assigns (its array is fetched again at each
                       ;; assignment): the alias is the same instance only while nothing in this LET assigns
                       ;; the source, in a binding or in the body (the expansion of INCF / DECF of a slot).
                       (or (not (struct-backing-assigned src))
                           (null (find-mutated-and-captured-vars
                                  (append body (mapcar (function second) binding-info))
                                  (list (first src))))))
              (push (list* (var-name var) (fourth b) (third src) (fourth src)
                           (fifth src) (nthcdr 5 src))
                    aliases))))))
    (nreverse aliases)))

(defun %init-constant-array (init)
  "C when INIT is C or (LOAD-TIME-VALUE C [READ-ONLY-P]) for a constant array C."
  (let ((c (if (and (consp init) (eq (car init) 'load-time-value)
                    (consp (cdr init)) (%ltv-constant-symbol-p (cadr init)))
               (cadr init)
               init)))
    (and (symbolp c) c (constant-array-numeric-info c) c)))

(defun %array-backing-source (init)
  "When INIT is a plain reference to a local whose element buffer is hoisted in
   the enclosing scope, that local's CSTATE-ARRAY-BACKING-LOCALS entry; else
   NIL. Re-checked the way ARRAY-BACKING-ENTRY does it (binding key, boxed
   flag). Asked in the scope INIT is evaluated in: an INLINE expansion binds
   VECTOR to the caller's VECTOR, and inside the LET the name already means the
   new binding."
  (and (symbolp init)
       init
       (not (constantp init))
       (boundp '*cstate*)
       (let ((e (assoc (var-name init) (cstate-array-backing-locals)
                       :test #'string=)))
         (and e
              (not (eq (fourth e) :bit))
              (eq (lookup-local init) (second e))
              (not (boxed-var-p init))
              e))))

(defun %alias-array-backing-bindings (entries binding-info mutated body)
  "Split ENTRIES, the LET's hoisted element buffers, into those that need a
   fetch of their own and aliases (entries whose BACKING-SYMBOL is the one an
   enclosing binding already fetched). Two values: the fetched entries and the
   aliases.

   A binding whose init is a plain reference to a local with a hoisted buffer
   (%ARRAY-BACKING-SOURCE) holds the same array as that local for as long as
   both live: neither is assigned (the source's entry exists only if its own
   body does not assign it, and this binding is in that body; this one is
   checked against MUTATED), and a simple array's storage is never replaced
   (see %SIMPLE-ARRAY-BACKING-KIND). So it can use the buffer already fetched.
   That is the shape an INLINE call takes: its expansion binds each parameter
   to the argument, and ironclad's UB64REF/LE expands UB32REF/LE twice and
   UB16REF/LE four times, each binding VECTOR to the caller's VECTOR and
   fetching the same buffer again.

   A declared binding is an alias only when its declaration gives the same
   buffer kind and store width as the source's; otherwise it keeps its own
   fetch (and the TYPE-ERROR that fetch signals above safety 0). A binding
   with no type declaration at all (a SETF expansion's temporary) becomes an
   alias of the source, with the source's kind and width: it is the source's
   value under another name."
  (let ((fetched '()) (aliases '()))
    (dolist (e entries)
      (let* ((b (find (first e) binding-info
                      :key (lambda (b) (var-name (first b))) :test #'string=))
             (src (and b (cdr (assoc (fourth b) *let-backing-sources*)))))
        (if (and src
                 (eql (fourth src) (fourth e))
                 (equal (fifth src) (fifth e))
                 (equal (seventh src) (seventh e))
                 (equal (eighth src) (eighth e)))
            (push (list (first e) (second e) (third src) (fourth e) (fifth e)
                        (sixth src) (seventh src) (eighth src) nil (tenth src))
                  aliases)
            (push e fetched))))
    (dolist (b binding-info)
      (let ((var (first b)))
        (unless (or (third b)
                    (find (var-name var) entries :key #'first :test #'string=)
                    (member (var-name var) mutated :test #'string=)
                    (not (eq (lookup-local var) (fourth b)))
                    (boxed-var-p var)
                    (%var-type-declared-p body var))
          (let ((src (cdr (assoc (fourth b) *let-backing-sources*))))
            (when src
              (push (list (var-name var) (fourth b) (third src) (fourth src)
                          (fifth src) (sixth src) (seventh src) (eighth src) nil (tenth src))
                    aliases))))))
    (values (nreverse fetched) (nreverse aliases))))

;;; ------------------------------------------------------------
;;; Counting variables of LOOP / DO / DOTIMES
;;; ------------------------------------------------------------
;;; A counting loop's variable starts at an integer, gains a constant DELTA per
;;; step and is tested against a limit before every step, so the values it can
;;; take are bounded by the start and the limit. The macros cannot use that
;;; themselves: the bound needs the ranges of the start and limit forms, which
;;; only the compiler knows, and it holds only if nothing else assigns the
;;; variable, which only the compiler can see through the body's macros. So
;;; they state the shape, as a declaration the compiler resolves here:
;;;
;;;   (%INDUCTION VAR DELTA LIMIT INCLUSIVE-P [:UNTIL-EQUAL])
;;;
;;; VAR is bound by this LET; DELTA is a nonzero integer (VAR goes up when it is
;;; positive); LIMIT is an integer or a variable; the test ends the loop when VAR
;;; passes LIMIT (or reaches it, when INCLUSIVE-P is NIL) before every step; and
;;; every step is an assignment of (%INDUCTION-NEXT VAR DELTA) (DOTIMES writes
;;; (%DOTIMES-1+ VAR)). With :UNTIL-EQUAL the test is (= VAR LIMIT) instead,
;;; which bounds VAR the same way only when VAR cannot step over LIMIT. Before a step VAR is within LIMIT, so after it VAR is at
;;; most DELTA past the limit; the start bounds the other side.
;;;
;;; When the claim checks out the declaration becomes (TYPE (INTEGER LO HI) VAR),
;;; and from there VAR is a declared bounded integer like any other. Otherwise it
;;; is dropped and VAR stays as untyped as before.

(defun %induction-step-value-p (form var)
  "True when FORM is the value a counting macro assigns to VAR as its step:
   (%INDUCTION-NEXT VAR DELTA), (%DOTIMES-1+ VAR), either inside THE, or either
   as the first form of a PROG1 (how LOOP steps several variables in parallel). Matched by name:
   the symbols may be interned in either compiler package."
  (and (consp form)
       (symbolp (car form))
       (let ((n (symbol-name (car form))))
         (cond ((string= n "PROG1")
                (and (consp (cdr form)) (%induction-step-value-p (cadr form) var)))
               ((string= n "THE")
                (and (consp (cdr form)) (consp (cddr form))
                     (%induction-step-value-p (caddr form) var)))
               ((or (string= n "%INDUCTION-NEXT") (string= n "%DOTIMES-1+"))
                (and (consp (cdr form)) (eq (cadr form) var)))
               (t nil)))))

(defun %hide-induction-steps (form var dummy budget)
  "FORM with every step assignment of VAR (see %INDUCTION-STEP-VALUE-P) made to
   DUMMY instead, copying only the conses on the way to one. BUDGET is a cons
   whose car counts the conses still allowed; when it runs out the walk throws
   to %INDUCTION-GIVE-UP. QUOTE is not entered (a literal may be circular)."
  (cond ((atom form) form)
        ((minusp (decf (car budget))) (throw '%induction-give-up nil))
        ((eq (car form) 'quote) form)
        ((and (symbolp (car form))
              (member (symbol-name (car form)) '("SETQ" "PSETQ" "LOOP-REALLY-DESETQ")
                      :test #'string=)
              (listp (cdr form)))
         (let ((out '()) (changed nil))
           (do ((tail (cdr form) (cddr tail)))
               ((atom tail) (when tail (setq out (cons tail out))))
             (let* ((v (car tail))
                    (val (if (consp (cdr tail)) (cadr tail) nil))
                    (hide (and (eq v var) (%induction-step-value-p val var)))
                    (new-val (%hide-induction-steps val var dummy budget)))
               (when (or hide (not (eq new-val val))) (setq changed t))
               (push (if hide dummy v) out)
               (when (consp (cdr tail)) (push new-val out))))
           (if changed (cons (car form) (nreverse out)) form)))
        (t (let ((a (%hide-induction-steps (car form) var dummy budget))
                 (d (%hide-induction-steps (cdr form) var dummy budget)))
             (if (and (eq a (car form)) (eq d (cdr form))) form (cons a d))))))

(defvar *induction-overflow-exits* '()
  "(KEY . UP) for the counting variables whose step leaves the loop through its
   exit form when the sum leaves int64 (see %INDUCTION-RANGE): KEY is the
   variable's slot, UP true when it counts up.")

(defun %induction-exit-form (body var)
  "The exit form of the first (SETQ VAR (%INDUCTION-NEXT VAR DELTA EXIT [AFTER]))
   in BODY, or NIL. AFTER is what runs after EXIT leaves the loop, when EXIT
   does not show it; the second value is EXIT with AFTER, for the check that
   neither reads VAR."
  (labels ((walk (x)
             (when (and (consp x) (not (eq (car x) 'quote)))
               (if (and (eq (car x) 'setq) (consp (cdr x)) (eq (cadr x) var)
                        (consp (cddr x)) (null (cdddr x)))
                   (let ((v (caddr x)))
                     (when (and (consp v) (symbolp (car v))
                                (string= (symbol-name (car v)) "%INDUCTION-NEXT")
                                (eq (cadr v) var)
                                (consp (cdddr v)))
                       (return-from %induction-exit-form
                         (values (cadddr v) `(progn ,@(cdddr v))))))
                   (loop for tail on x
                         while (consp tail)
                         do (walk (car tail)))))))
    (walk body)
    nil))

(defun %form-references-p (form var)
  (let* ((*bmr-cache* (or *bmr-cache* (make-hash-table :test #'eq)))
         (s (%fmc-summary form nil 0))
         (n (var-name var)))
    (or (member n (mapcar #'var-name (car s)) :test #'string=)
        (member n (mapcar #'var-name (cadr s)) :test #'string=)
        (member n (mapcar #'var-name (cddr s)) :test #'string=))))

(defun %induction-var-typed-p (var specs)
  "True when a declaration among SPECS other than the counting macros' own
   gives VAR a type that leaves out some integer."
  (some (lambda (d)
          (and (consp d) (symbolp (car d))
               (not (member (symbol-name (car d))
                            '("%INDUCTION" "%INDUCTION-COMPANION" "IGNORE" "IGNORABLE"
                              "DYNAMIC-EXTENT" "SPECIAL" "OPTIMIZE" "INLINE"
                              "NOTINLINE" "FTYPE" "DECLARATION")
                            :test #'string=))
               (member var (if (string= (symbol-name (car d)) "TYPE") (cddr d) (cdr d))
                       :test #'eq)
               (not (ignore-errors
                     (subtypep 'integer (if (string= (symbol-name (car d)) "TYPE")
                                            (cadr d)
                                            (car d)))))))
        specs))

(defvar *induction-delta-signs* '()
  "(KEY . SIGN) for the variables whose sign (:NONNEG or :NONPOS) a
   %INDUCTION-VERSION has tested before the copy being compiled, and which
   nothing assigns in it.")

(defun %induction-delta-var-range (v)
  "The range of the variable V as a counting variable's step, or NIL: V is a
   lexical variable nothing outside this function can assign, or a constant."
  (and (symbolp v) v
       (not (global-special-p v))
       (not (nth-value 1 (lookup-symbol-macro v)))
       (or (not (lookup-local v)) (not (boxed-var-p v)))
       (let ((r (expr-int-range v))
             (sign (and (lookup-local v)
                        (cdr (assoc (lookup-local v) *induction-delta-signs*
                                    :test #'equal)))))
         (cond ((null r) nil)
               ((eq sign :nonneg) (and (<= 0 (cdr r)) (cons (max 0 (car r)) (cdr r))))
               ((eq sign :nonpos) (and (<= (car r) 0) (cons (car r) (min 0 (cdr r)))))
               (t r)))))

(defun compile-induction-version (expr)
  (destructuring-bind (v sign typed generic) (cdr expr)
    (let ((r (%induction-delta-var-range v)))
      (cond ((null r) (compile-expr generic))
            ((if (eq sign :nonneg) (>= (car r) 0) (<= (cdr r) 0))
             (compile-expr typed))
            ((or (not (lookup-local v))
                 (find-mutated-and-captured-vars (list typed) (list (var-name v))))
             (compile-expr generic))
            (t (compile-expr
                `(if (,(if (eq sign :nonneg) '>= '<=) ,v 0)
                     (%induction-signed ,v ,sign ,typed)
                     ,generic)))))))

(defun compile-induction-limit-version (expr)
  "(%INDUCTION-LIMIT-VERSION N EXP): EXP, a DO counted up to the variable N. When N has no known range, is a lexical
   variable that EXP neither assigns nor captures and is not a special variable, the loop is compiled twice: once
   with N declared FIXNUM, entered when N is a fixnum, and once as written."
  (destructuring-bind (lim exp) (cdr expr)
    (cond ((or (not (lookup-local lim)) (expr-int-range lim) (fixnum-exact-p lim)
               (boxed-var-p lim) (global-special-p lim) (nth-value 1 (lookup-symbol-macro lim))
               (find-mutated-and-captured-vars (list exp) (list (var-name lim))))
           (compile-expr exp))
          (t (compile-expr
              `(if (typep ,lim 'fixnum)
                   (locally (declare (fixnum ,lim)) ,exp)
                   ,exp))))))

(defun compile-induction-signed (expr)
  (destructuring-bind (v sign form) (cdr expr)
    (let ((*induction-delta-signs* (if (lookup-local v)
                                       (acons (lookup-local v) sign *induction-delta-signs*)
                                       *induction-delta-signs*)))
      (compile-expr form))))

(defun %induction-delta-range (delta more &optional binding-info mutated)
  "The range of DELTA's value, a variable V or (- V), when the direction the
   end test names in MORE (:UP or :DOWN) holds for every value it can take.
   A V the same LET binds (LOOP's BY) has the range of its init when nothing
   assigns it."
  (let* ((v (if (consp delta) (cadr delta) delta))
         (lb (assoc v binding-info :test #'eq))
         (r (cond ((null lb) (%induction-delta-var-range v))
                  ((or (third lb) (member (var-name v) mutated :test #'string=)) nil)
                  (t (expr-int-range (second lb)))))
         (r (and r (if (consp delta) (cons (- (cdr r)) (- (car r))) r))))
    (cond ((null r) nil)
          ((member :up more) (and (>= (car r) 0) r))
          ((member :down more) (and (<= (cdr r) 0) r))
          (t nil))))

(defun %induction-range (spec binding-info real-body mutated &optional captured all-specs)
  "The (LO . HI) range an (%INDUCTION VAR DELTA LIMIT INCLUSIVE-P) declaration
   proves for VAR, or NIL. Called with the LET's enclosing scope in effect, so
   EXPR-INT-RANGE of an init form, or of a LIMIT variable this LET does not
   bind, sees what the form itself sees.
   A second value true means the range was cut at the int64 bound: the last
   step of VAR may pass it, and that step must take the exit form instead of
   storing (*INDUCTION-OVERFLOW-EXITS*). Only when the step has an exit form
   that does not read VAR, nothing captures VAR, and VAR has no declared type."
  (destructuring-bind (&optional var delta limit inclusive &rest more) (cdr spec)
    ;; A LIMIT that names a constant (a DEFCONSTANT or a symbol macro of an integer) is the integer it stands for.
    (let ((f (and limit (symbolp limit) (not (assoc limit binding-info :test #'eq))
                  (fold-constant-symbol limit))))
      (when (integerp f) (setq limit f)))
    (let ((b (and (symbolp var) var (assoc var binding-info :test #'eq)))
          (rd (cond ((integerp delta) (and (/= delta 0) (cons delta delta)))
                    ((member :until-equal more) nil)
                    (t (%induction-delta-range delta more binding-info mutated)))))
      (when (and b
                 (not (third b))
                 rd
                 (or (integerp limit)
                     (and limit (symbolp limit)
                          (not (nth-value 1 (lookup-symbol-macro limit))))))
        (let ((rs (expr-int-range (second b)))
              (up (if (integerp delta) (plusp delta) (member :up more)))
              (rl (if (integerp limit)
                      (cons limit limit)
                      (let ((lb (assoc limit binding-info :test #'eq)))
                        (cond ((null lb)
                               (and (not (global-special-p limit))
                                    (expr-int-range limit)))
                              ((or (third lb)
                                   (member (var-name limit) mutated :test #'string=))
                               nil)
                              (t (expr-int-range (second lb))))))))
          (when (and rs rl
                     (or (not (member :until-equal more))
                         (%induction-reaches-limit-p delta rs rl))
                     ;; Nothing assigns VAR but its own steps.
                     (catch '%induction-give-up
                       (not (member (var-name var)
                                    (find-mutated-and-captured-vars
                                     (%hide-induction-steps real-body var
                                                            (make-symbol "STEP")
                                                            (list 200000))
                                     (list (var-name var)))
                                    :test #'string=))))
            (let ((r (if up
                         (cons (car rs)
                               (max (cdr rs) (+ (cdr rl) (cdr rd) (if inclusive 0 -1))))
                         (cons (min (car rs) (+ (car rl) (car rd) (if inclusive 0 1)))
                               (cdr rs)))))
              (cond ((range-fits-int64-p r) r)
                    ((and (range-fits-int64-p rs)
                          (range-fits-int64-p rl)
                          (range-fits-int64-p rd)
                          (not (member :until-equal more))
                          (not (member (var-name var) captured :test #'string=))
                          (not (%induction-var-typed-p var all-specs))
                          (multiple-value-bind (exit all) (%induction-exit-form real-body var)
                            (and exit (not (%form-references-p all var)))))
                     (values (if up
                                 (cons (car r) +int64-max+)
                                 (cons +int64-min+ (cdr r)))
                             t))
                    (t nil)))))))))

(defun %induction-reaches-limit-p (delta rs rl)
  "True when a variable starting in RS and stepped by DELTA passes through
   every limit in RL exactly, before going past it: the limit is never behind
   the start, and the distance is a multiple of DELTA."
  (if (plusp delta)
      (and (<= (cdr rs) (car rl))
           (or (= delta 1)
               (and (= (car rs) (cdr rs)) (= (car rl) (cdr rl))
                    (zerop (mod (- (car rl) (car rs)) delta)))))
      (and (>= (car rs) (cdr rl))
           (or (= delta -1)
               (and (= (car rs) (cdr rs)) (= (car rl) (cdr rl))
                    (zerop (mod (- (car rs) (car rl)) (- delta))))))))

(defun %resolve-induction-declarations (body binding-info real-body mutated sequential-p
                                         &optional captured)
  "BODY with each leading (%INDUCTION ...) declaration replaced by the
   (TYPE (INTEGER LO HI) VAR) it proves, or dropped when it proves nothing (a
   LET* is not resolved: its inits see their earlier siblings). BODY itself when
   it has none. The second value lists the slot keys of the variables whose
   range was cut at the int64 bound (see %INDUCTION-RANGE)."
  (flet ((induction-spec-p (d)
           (and (consp d) (symbolp (car d))
                (member (symbol-name (car d)) '("%INDUCTION" "%INDUCTION-COMPANION")
                        :test #'string=))))
    (if (not (loop for form in body
                   while (and (consp form) (eq (car form) 'declare))
                   thereis (some #'induction-spec-p (cdr form))))
        body
        (let ((rest body) (decls '()) (exits '())
              (all (loop for form in body
                         while (and (consp form) (eq (car form) 'declare))
                         append (cdr form))))
          (loop while (and (consp (car rest)) (eq (car (car rest)) 'declare))
                do (let ((specs '()))
                     (dolist (d (cdr (pop rest)))
                       (if (not (induction-spec-p d))
                           (push d specs)
                           (multiple-value-bind (r cut)
                               (and (not sequential-p)
                                    (if (string= (symbol-name (car d)) "%INDUCTION")
                                        (%induction-range d binding-info
                                                          real-body mutated captured all)
                                        (%induction-companion-range
                                         d all binding-info real-body mutated)))
                             (when cut
                               (push (cons (fourth (assoc (cadr d) binding-info :test #'eq))
                                           (let ((delta (caddr d)))
                                             (if (integerp delta)
                                                 (plusp delta)
                                                 (and (member :up (cddddr (cdr d))) t))))
                                     exits))
                             (when r
                               (push `(type (integer ,(car r) ,(cdr r)) ,(cadr d))
                                     specs)
                               (dolist (w (%induction-sibling-ranges d binding-info mutated))
                                 (push w specs))))))
                     (push (cons 'declare (nreverse specs)) decls)))
          (values (append (nreverse decls) rest) exits)))))

(defun %induction-sibling-ranges (spec binding-info mutated)
  "Type declarations for the limit and the step variable of the %INDUCTION
   SPEC when the same LET binds them (LOOP's limit and BY) and nothing assigns
   them: the range of the init, so that the end test and the step read int64."
  (let ((delta (third spec)))
    (loop for w in (list (fourth spec) (if (consp delta) (cadr delta) delta))
          for lb = (and w (symbolp w) (assoc w binding-info :test #'eq))
          for rw = (and lb (not (third lb))
                        (not (member (var-name w) mutated :test #'string=))
                        (expr-int-range (second lb)))
          when (and rw (range-fits-int64-p rw))
            collect `(type (integer ,(car rw) ,(cdr rw)) ,w))))

(defun %induction-companion-range (spec all-specs binding-info real-body mutated)
  "The (LO . HI) range of W for (%INDUCTION-COMPANION W DELTA IND): W is
   stepped by DELTA each time the counting variable IND is stepped, and by
   nothing else, so it takes at most as many steps as IND's proven range
   allows from IND's initial value. NIL when IND has no range or W is
   assigned elsewhere."
  (destructuring-bind (&optional var delta ind &rest more) (cdr spec)
    (declare (ignore more))
    (let* ((b (and (symbolp var) var (assoc var binding-info :test #'eq)))
           (ib (and (symbolp ind) ind (assoc ind binding-info :test #'eq)))
           (ispec (find-if (lambda (d)
                             (and (consp d) (symbolp (car d))
                                  (string= (symbol-name (car d)) "%INDUCTION")
                                  (consp (cdr d)) (eq (cadr d) ind)))
                           all-specs))
           (idelta (and ispec (caddr ispec))))
      (when (and b ib ispec (not (third b))
                 (integerp delta) (/= delta 0)
                 (integerp idelta) (/= idelta 0))
        (let ((rw (expr-int-range (second b)))
              (ri0 (expr-int-range (second ib)))
              (ri (multiple-value-bind (r cut)
                      (%induction-range ispec binding-info real-body mutated)
                    (and (not cut) r))))
          (when (and rw ri0 ri
                     (catch '%induction-give-up
                       (not (member (var-name var)
                                    (find-mutated-and-captured-vars
                                     (%hide-induction-steps real-body var
                                                            (make-symbol "STEP")
                                                            (list 200000))
                                     (list (var-name var)))
                                    :test #'string=))))
            (let* ((n (if (plusp idelta)
                          (floor (- (cdr ri) (car ri0)) idelta)
                          (floor (- (cdr ri0) (car ri)) (- idelta))))
                   (r (if (plusp delta)
                          (cons (car rw) (+ (cdr rw) (* n delta)))
                          (cons (+ (car rw) (* n delta)) (cdr rw)))))
              (and (>= n 0) (range-fits-int64-p r) r))))))))

(defun %bounded-loop-candidate (body binding-info real-body sequential-p)
  "*BOUNDED-LOOP-CANDIDATE* for a LET whose body is one TAGBODY and whose
   %INDUCTION variable starts at 0 or above and counts up."
  (unless sequential-p
    (let ((spec (loop for form in body
                      while (and (consp form) (eq (car form) 'declare))
                      thereis (find-if (lambda (d)
                                         (and (consp d) (symbolp (car d))
                                              (string= (symbol-name (car d)) "%INDUCTION")))
                                       (cdr form)))))
      (when (and spec
                 (= (length real-body) 1)
                 (consp (car real-body))
                 (eq (caar real-body) 'tagbody))
        (destructuring-bind (&optional var delta limit inclusive &rest more) (cdr spec)
          (declare (ignore more))
          (let ((b (and var (symbolp var) (assoc var binding-info :test #'eq))))
            (when (and b (not (third b))
                       (integerp delta) (plusp delta)
                       (or (integerp limit) (and limit (symbolp limit)))
                       (let ((r (expr-int-range (second b))))
                         (and r (>= (car r) 0))))
              (list (car real-body) var limit inclusive delta
                    (let ((r (expr-int-range (second b))))
                      (and (eql (car r) (cdr r)) (car r)))))))))))

(defun %maybe-guard-split (vars bindings body real-body sequential-p boolean-tail)
  "The LET rewritten as a pair of copies of its body chosen by a guard on the values of VARS, or NIL.
   VARS are undeclared variables the body only steps (INCF / DECF by a small constant) whose init is only
   known to fit int64. Each init is evaluated once into a FIXNUM temporary (a long slot: no box is made
   for it). When every temporary is within +AVT-STEP-INIT-BOUND+, the first copy binds the variables
   declared FIXNUM (long slots), as for any step counter that starts small; otherwise the second copy runs,
   the body as written over variables bound to the same values. Both copies are the same code, so the
   answer is the same. NIL when a declaration of the body names one of the variables."
  (declare (ignorable real-body))
  (when (and vars (not sequential-p) (not boolean-tail) (not *in-guard-split*)
             (< (%form-size body 401) 401)
             (every (lambda (v) (and (symbolp v) v)) vars))
    (let ((rest body) (decls '()))
      (loop while (and (consp rest) (consp (car rest)) (eq (caar rest) 'declare))
            do (push (pop rest) decls))
      (setf decls (nreverse decls))
      (when (and rest
                 (notany (lambda (v) (%tree-mentions-p decls (list v))) vars))
        (let* ((bound +avt-step-init-bound+)
               (temps (mapcar (lambda (v) (gensym (symbol-name v))) vars))
               (new-bindings
                 (mapcar (lambda (b)
                           (let* ((name (if (consp b) (car b) b))
                                  (pos (position name vars)))
                             (if pos
                                 (list (nth pos temps) (and (consp b) (cadr b)))
                                 b)))
                         bindings)))
          `(let ,new-bindings
             (declare (type fixnum ,@temps))
             ,@decls
             (if (and ,@(mapcar (lambda (tmp) `(<= ,(- bound) ,tmp ,bound)) temps))
                 (let ,(mapcar #'list vars temps)
                   (declare (type fixnum ,@vars))
                   ,@rest)
                 (let ,(mapcar #'list vars temps)
                   ,@rest))))))))

(defvar *in-dim-guard* nil
  "True while a LET rewritten by %MAKE-ARRAY-DIM-GUARD is being compiled: no second rewrite inside it.")

(defun %make-array-dim-guard (bindings body sequential-p)
  "The LET rewritten with a guard on the dimension of its (MAKE-ARRAY D :ELEMENT-TYPE 'T ...) inits, or NIL.
   D is a plain variable of no known type, so the result might be an array of any rank (D could hold a list of
   dimensions) and the arrays are not known: every AREF of them is generic and boxes the element. When D is a
   fixnum, which is the case a program means, the first copy of the LET binds a FIXNUM variable of the same value
   as D for the dimension, which makes the arrays rank-1 simple arrays of a known element type; otherwise the
   second copy is the LET as written. Both copies are the same code, so the answer is the same. NIL for a LET*,
   when no init has that shape, when D is a special, is assigned, or is named by a declaration of the body, or for
   a large body."
  (when (and (not sequential-p) (not *in-dim-guard*) (not *in-guard-split*)
             (< (%form-size body 401) 401))
    (let ((dims '()))
      (dolist (b bindings)
        (when (and (consp b) (consp (cdr b)))
          (let ((init (cadr b)))
            (when (and (consp init) (eq (car init) 'make-array)
                       (not (local-function-entry 'make-array))
                       (consp (cdr init))
                       (let ((d (cadr init)))
                         (and (symbolp d) d (not (keywordp d)) (not (eq d t))
                              (not (global-special-p d))
                              ;; the guard reads D before every init: nothing evaluated ahead of
                              ;; this MAKE-ARRAY may give it another value
                              (not (boxed-var-p d))
                              (loop for before in bindings
                                    until (eq before b)
                                    never (and (consp before) (consp (cdr before))
                                               (let ((form (cadr before)))
                                                 (or (%let-subst-hidden-reads-p form)
                                                     (%tree-mentions-p
                                                      (if (and (consp form) (eq (car form) 'make-array)
                                                               (consp (cdr form)) (eq (cadr form) d))
                                                          (cddr form)
                                                          form)
                                                      (list d))))))
                              (not (fixnum-typed-p d))
                              (not (nth-value 1 (lookup-symbol-macro d)))))
                       ;; a constant :ELEMENT-TYPE that is the only thing deciding the array's type
                       (loop for tail on (cddr init) by #'cddr
                             thereis (and (symbolp (car tail)) (string= (symbol-name (car tail)) "ELEMENT-TYPE")
                                          (consp (cdr tail)) (consp (cadr tail)) (eq (car (cadr tail)) 'quote))))
              (pushnew (cadr init) dims)))))
      (when (and dims
                 (null (find-mutated-and-captured-vars (append (mapcar (lambda (b) (and (consp b) (cdr b))) bindings) body)
                                                       (mapcar #'var-name dims)))
                 (let ((rest body))
                   (loop while (and (consp rest) (consp (car rest)) (eq (caar rest) 'declare)) do (pop rest))
                   (notany (lambda (d) (%tree-mentions-p (ldiff body rest) (list d))) dims)))
        (let* ((dims (reverse dims))
               (temps (mapcar (lambda (d) (gensym (symbol-name d))) dims))
               (fast-bindings
                 (mapcar (lambda (b)
                           (let ((init (and (consp b) (consp (cdr b)) (cadr b))))
                             (if (and (consp init) (eq (car init) 'make-array) (consp (cdr init))
                                      (member (cadr init) dims))
                                 (list* (car b) (list* 'make-array (nth (position (cadr init) dims) temps) (cddr init))
                                        (cddr b))
                                 b)))
                         bindings)))
          `(let ,(mapcar #'list temps dims)
             (if (and ,@(mapcar (lambda (tmp) `(typep ,tmp 'fixnum)) temps))
                 (let ,(mapcar #'list temps temps)
                   (declare (type fixnum ,@temps))
                   (let ,fast-bindings ,@body))
                 (let ,bindings ,@body))))))))

(defun %literal-typed-array-init-p (init)
  "True for (MAKE-ARRAY ... :ELEMENT-TYPE 'SPEC) with a quoted SPEC other than T: the one form whose binding a
   later binding of the same LET can use for type inference (the element type is the variable's type)."
  (and (consp init) (eq (car init) 'make-array)
       (not (local-function-entry 'make-array))
       (not (macrolet-shadowed-p 'make-array))
       (loop for tail on (cddr init) by #'cddr
             thereis (and (eq (car tail) :element-type) (consp (cdr tail))
                          (let ((spec (cadr tail)))
                            (and (consp spec) (eq (car spec) 'quote) (consp (cdr spec))
                                 (not (eq (cadr spec) t))))))))

(defun %let*-nested-form (bindings body &optional (sequential-p t))
  "The LET* BINDINGS BODY as nested single-binding LETs, each with the declarations of its variable, when a
   later init reads an earlier variable that has a type declaration: (let* ((h (aref v i)) (s (ash h 24))) (declare
   (type (unsigned-byte 8) h)) ...). The inits of a LET* see their earlier siblings, which the range
   analyses of a parallel LET cannot assume, so S stayed a boxed variable of unknown range; as nested LETs
   each init is evaluated in the scope with the declared H bound, and each variable is analysed on its own. Same
   meaning. NIL (no change) for anything else: a special, a declaration of another kind or of a variable this
   LET* does not bind.
   Also, with or without declarations, when a binding is (MAKE-ARRAY ... :ELEMENT-TYPE 'SPEC) and a later binding
   follows (the accumulator next to the array it sums): the array variable is then in scope of the later
   variable's analysis, which is what lets it be a native number. A parallel LET (SEQUENTIAL-P false) is nested the
   same way only when no init mentions any variable the LET binds (it would read the outer binding of that
   name), where the two forms mean the same."
  (let ((rest body) (decls '()))
    (loop while (and (consp rest) (consp (car rest)) (eq (caar rest) 'declare))
          do (push (pop rest) decls))
    (setf decls (nreverse decls))
    (let* ((names (mapcar (lambda (b) (if (consp b) (car b) b)) bindings))
           (specs (loop for d in decls append (copy-list (cdr d))))
           (typed '()) (per-var '()) (global '())
           (array-first (loop for tail on bindings
                              thereis (and (cdr tail) (consp (car tail)) (consp (cdar tail))
                                           (%literal-typed-array-init-p (cadar tail))))))
      (when (and (or decls array-first)
                 (or sequential-p
                     (and array-first
                          (notany (lambda (b) (and (consp b) (consp (cdr b))
                                                   (%let-subst-hidden-reads-p (cadr b))))
                                  bindings)
                          (= (length names) (length (remove-duplicates names)))
                          (notany (lambda (b) (and (consp b) (consp (cdr b))
                                                   (%tree-mentions-p (cadr b) names)))
                                  bindings)))
                 (every (lambda (n) (and (symbolp n) n)) names)
                 (notany (lambda (n) (global-special-p n)) names))
        (dolist (s specs)
          (cond ((not (and (consp s) (symbolp (car s)) (listp (cdr s)) (null (cdr (last s))))) (return-from %let*-nested-form nil))
                ((eq (car s) 'optimize) (push s global))
                ((member (car s) '(ignore ignorable))
                 (dolist (v (cdr s))
                   (unless (member v names) (return-from %let*-nested-form nil))
                   (push (cons v (list (car s) v)) per-var)))
                ((eq (car s) 'type)
                 (dolist (v (cddr s))
                   (unless (member v names) (return-from %let*-nested-form nil))
                   (push v typed)
                   (push (cons v (list 'type (cadr s) v)) per-var)))
                ((member (car s) '(special dynamic-extent inline notinline ftype declaration))
                 (return-from %let*-nested-form nil))
                (t ;; (TYPE-NAME VAR...)
                 (dolist (v (cdr s))
                   (unless (member v names) (return-from %let*-nested-form nil))
                   (push v typed)
                   (push (cons v (list (car s) v)) per-var)))))
        ;; some later init mentions an earlier typed variable
        (when (multiple-value-bind (mutated captured)
                   (find-mutated-and-captured-vars rest (mapcar #'var-name names))
                 (or (and array-first (null (intersection mutated captured :test #'string=)))
                     (and (null mutated)
                          (loop for tail on bindings
                                for b = (car tail)
                                for v = (if (consp b) (car b) b)
                                thereis (and (member v typed)
                                             (some (lambda (later) (and (consp later) (cdr later)
                                                                        (%tree-mentions-p (cadr later) (list v))))
                                                   (cdr tail)))))))
          (let ((form `(progn ,@rest)))
            (loop for b in (reverse bindings)
                  for v = (if (consp b) (car b) b)
                  do (setf form `(let (,b)
                                   (declare ,@(reverse (loop for e in per-var when (eq (car e) v) collect (cdr e))))
                                   ,form)))
            ;; the OPTIMIZE declarations on the outermost LET
            (when global
              (setf form `(locally (declare ,@(reverse global)) ,form)))
            form))))))

(defun %compile-let (bindings body sequential-p &optional boolean-tail)
  "Compile (let bindings body...) or (let* bindings body...)."
  (warn-unknown-declared-types body)
  (let ((guarded (and (not boolean-tail) (%make-array-dim-guard bindings body sequential-p))))
    (when guarded
      (return-from %compile-let (let ((*in-dim-guard* t)) (compile-form guarded)))))
  (when (and (cdr bindings) (not boolean-tail))
    (let ((nested (%let*-nested-form bindings body sequential-p)))
      (when nested
        (return-from %compile-let (compile-form nested)))))
  (let ((no-raw '()))
    (block compile-let
      (let ((split (catch '%let-guard-split
                     (loop
                       (multiple-value-bind (instrs failed)
                           (%compile-let-1 bindings body sequential-p boolean-tail no-raw)
                         (if failed
                             (setf no-raw (append failed no-raw))
                             (return-from compile-let instrs)))))))
        (let ((*in-guard-split* t))
          (compile-form split))))))

(defun %raw-array-init-shape (init)
  "KIND and length N when INIT is (MAKE-ARRAY N :ELEMENT-TYPE 'SPEC) with a literal
   N and a SPEC whose rank-1 simple array has a numeric element buffer."
  (when (and (consp init)
             (eq (car init) 'make-array)
             (not (local-function-entry 'make-array))
             (not (macrolet-shadowed-p 'make-array))
             (= (length init) 4)
             (integerp (second init))
             (<= 0 (second init) (expt 2 24))
             (keywordp (third init))
             (string= (symbol-name (third init)) "ELEMENT-TYPE")
             (let ((f (fourth init)))
               (and (consp f) (eq (car f) 'quote) (consp (cdr f)) (null (cddr f)))))
    (let ((kind (%simple-array-backing-kind
                 (list 'simple-array (cadr (fourth init)) (list (second init))))))
      (when (and kind (not (eq kind :char)))
        (values kind (second init))))))

(defun %raw-array-plan (binding-info body real-body mutated captured no-raw)
  "*RAW-ARRAY-PLAN* entries for the bindings of this LET whose init
   %RAW-ARRAY-INIT-SHAPE accepts and whose variable is lexical, not assigned,
   not captured and not declared. Whether the variable's value is ever needed
   is decided after the body is compiled (%RAW-ARRAY-FAILURES); the LET is then
   compiled again without it, so the forms must be safe to compile twice."
  (unless (or *emit-source-lines* *emit-frame-locals*)
    (let ((plan '()))
      (dolist (b binding-info)
        (let ((var (first b)))
          (multiple-value-bind (kind n) (%raw-array-init-shape (second b))
            (when (and kind
                       (not (third b))
                       (not (member (var-name var) mutated :test #'string=))
                       (not (member (var-name var) captured :test #'string=))
                       (not (member (var-name var) no-raw :test #'string=))
                       (not (%var-type-declared-p body var))
                       (%raw-array-uses-p var real-body))
              (push (list (fourth b) (gen-local "ABACK") kind n (var-name var))
                    plan)))))
      (and plan
           (%backing-duplicable-p real-body)
           (%backing-duplicable-p (mapcar #'second binding-info))
           (nreverse plan)))))

(defun %raw-array-uses-p (var tree)
  "T when every occurrence of VAR in TREE is the array of an AREF or a LENGTH,
   an argument of a two-argument REPLACE, quoted (a macro may build the AREF), or
   in a DYNAMIC-EXTENT, IGNORE or IGNORABLE declaration. MACROLET definitions
   are not looked at. A cheap filter: %RAW-ARRAY-FAILURES decides."
  (labels ((ok-parent-p (form)
             (and (symbolp (car form))
                  (let ((op (symbol-name (car form))))
                    (cond ((member op '("AREF" "LENGTH") :test #'string=)
                           (eq (cadr form) var))
                          ((string= op "REPLACE")
                           (and (consp (cddr form)) (null (cdddr form))))
                          (t (member op '("DYNAMIC-EXTENT" "IGNORE" "IGNORABLE"
                                          "QUOTE")
                                     :test #'string=))))))
           (walk (form)
             (or (atom form)
                 ;; Quoted data may be circular, and is no code (VAR may occur in it, as OK-PARENT-P allows).
                 (and (symbolp (car form)) (string= (symbol-name (car form)) "QUOTE"))
                 (and (symbolp (car form))
                      (string= (symbol-name (car form)) "MACROLET")
                      (consp (cdr form))
                      (walk (cddr form)))
                 (and (or (not (loop for tail on form thereis (eq (car tail) var)))
                          (ok-parent-p form))
                      (loop for tail on form
                            always (and (walk (car tail))
                                        (not (eq (cdr tail) var))))))))
    (walk tree)))

(defun %let-init-code (key init-form)
  (let ((raw (assoc key *raw-array-plan*)))
    (cond (raw
           (destructuring-bind (aback kind n) (cdr (butlast raw))
             (let ((type (%backing-slot-type kind)))
               `((:declare-local ,aback ,type)
                 (:ldc-i4 ,n)
                 (:newarr ,(subseq type 0 (- (length type) 2)))
                 (:stloc ,aback)
                 (:ldnull)))))
          (init-form (compile-expr init-form))
          (t (emit-nil)))))

(defun %raw-array-failures (plan instrs)
  "The names in PLAN whose slot INSTRS reads other than to discard the value."
  (loop for (key nil nil nil name) in plan
        unless (%raw-array-slot-unread-p key instrs)
          collect name))

(defun %raw-array-slot-unread-p (key instrs)
  "T when INSTRS has the init's store into KEY and no read of it that is not
   discarded. A missing store means ELIMINATE-SINGLE-REF-LOCALS moved the init's
   value to its one read."
  (let ((total 0) (allowed 0) (stores 0))
    (labels ((walk (x)
               (cond ((eq x key) (incf total))
                     ;; (:load-const OBJ) holds a data literal, which may be circular; it is never SIL.
                     ((and (consp x) (eq (car x) :load-const)) nil)
                     ((consp x) (walk (car x)) (walk (cdr x))))))
      (walk instrs))
    (loop for tail on instrs
          for ins = (car tail)
          do (when (and (consp ins) (eq (second ins) key))
               (case (car ins)
                 (:declare-local (incf allowed))
                 (:stloc (incf allowed) (incf stores))
                 (:ldloc
                  (let ((next (cdr tail)))
                    (loop while (equal (car next) '(:call "Runtime.UnwrapMv"))
                          do (setf next (cdr next)))
                    (when (equal (car next) '(:pop))
                      (incf allowed)))))))
    (and (= stores 1) (= total allowed))))

;;; A LET is compiled in two steps so that the body, which may hold the next
;;; LET of a deep nest, is not compiled under the large frame of the first:
;;; every frame on the stack is scanned at each collection, and its cost grows
;;; with the references the frame keeps live.

(defun %let-plan-result (kind inner-vals bounded body-args assemble raw-plan)
  "What %LET-PLAN hands back where the body would be compiled: the values of the
   specials it binds around the whole LET, which %COMPILE-LET-1 binds again in
   the same order; KIND (:LET or :LET*) and the values of the specials bound
   around the body for it (INNER-VALS); (BOUNDED-CANDIDATE) when
   *BOUNDED-LOOP-CANDIDATE* is bound around the body itself; the arguments of
   COMPILE-LET-BODY-INSTRS; ASSEMBLE (body instructions -> the LET's
   instructions); and RAW-PLAN."
  (list (list *let-backing-sources* *let-float-range-inits* *let-int-range-inits*
              *let-proven-type-inits* *induction-overflow-exits* *raw-array-plan*
              *raw-array-backings*)
        kind inner-vals bounded body-args assemble raw-plan))

(defun %let-plan-body (bounded body-args)
  (destructuring-bind (real-body body binding-info let-bound-names
                       needs-boxing mutated special-syms
                       declared-specials boolean-tail
                       &optional sequential-p)
      body-args
    (if bounded
        (let ((*bounded-loop-candidate* (car bounded)))
          (compile-let-body-instrs real-body body binding-info let-bound-names
                                   needs-boxing mutated special-syms declared-specials
                                   boolean-tail sequential-p))
        (compile-let-body-instrs real-body body binding-info let-bound-names
                                 needs-boxing mutated special-syms declared-specials
                                 boolean-tail sequential-p))))

(defun %compile-let-1 (bindings body sequential-p boolean-tail no-raw)
  "Compile a LET (SEQUENTIAL-P false) or LET*. Values: the instructions, and the
   failures of its raw array plan."
  (destructuring-bind (outer-vals kind inner-vals bounded body-args assemble raw-plan)
      (%let-plan bindings body sequential-p boolean-tail no-raw)
    (let* ((*let-backing-sources* (pop outer-vals))
           (*let-float-range-inits* (pop outer-vals))
           (*let-int-range-inits* (pop outer-vals))
           (*let-proven-type-inits* (pop outer-vals))
           (*induction-overflow-exits* (pop outer-vals))
           (*raw-array-plan* (pop outer-vals))
           (*raw-array-backings* (pop outer-vals))
           (instrs
             (ecase kind
               (:let (let* ((*cstate* (pop inner-vals))
                            (*specials* (pop inner-vals))
                            (*symbol-macros* (pop inner-vals)))
                       (funcall assemble (%let-plan-body bounded body-args))))
               (:let* (let* ((*specials* (pop inner-vals))
                             (*symbol-macros* (pop inner-vals))
                             (*fixnum-locals* (pop inner-vals))
                             (*character-locals* (pop inner-vals))
                             (*double-float-locals* (pop inner-vals))
                             (*single-float-locals* (pop inner-vals))
                             (*decimal-locals* (pop inner-vals))
                             (*cstate* (pop inner-vals)))
                        (funcall assemble (%let-plan-body bounded body-args)))))))
      (values instrs (and raw-plan (%raw-array-failures raw-plan instrs))))))

(defun %let-plan (bindings body sequential-p boolean-tail no-raw)
  "Everything %COMPILE-LET-1 does before the body is compiled: see %LET-PLAN-RESULT."
  (multiple-value-bind (declared-specials real-body) (extract-specials body)
    ;; Before the capture/mutation scan below, so that a variable the chunks
    ;; assign to is boxed like any other captured-and-mutated variable.
    (setf real-body (%maybe-chunk-let-body real-body body))
    (let* ((all-specials (append declared-specials *specials*))
           ;; Parse bindings
           (parsed (mapcar (lambda (b)
                             (if (consp b)
                                 (list (check-binding-name (car b) "LET") (cadr b))
                                 (list (check-binding-name b "LET") nil)))
                           bindings))
           ;; Classify into lexical and special
           ;; Only globally special vars (defvar/proclaim) or vars in this let's own declares
           ;; force dynamic binding. Outer locally-declared specials do NOT propagate to bindings.
           (binding-info
             (mapcar (lambda (p)
                       (let* ((var (first p))
                              (init (second p))
                              (is-special (or (member var declared-specials)
                                              (global-special-p var))))
                         (list var init is-special (gen-local (var-name var)))))
                     parsed))
           ;; Bindings that copy a local with a hoisted element buffer, looked
           ;; up here, in the scope the inits are evaluated in, before this
           ;; LET's own names shadow anything (see %ALIAS-ARRAY-BACKING-BINDINGS).
           (*let-backing-sources* (%let-backing-sources binding-info sequential-p))
           ;; Pre-scan for mutable captures in body (and init forms for let*)
           (var-names (mapcar #'first parsed))
           ;; For let*, lambdas in init forms can capture+mutate earlier vars
           (scan-forms (if sequential-p
                           (append (remove nil (mapcar #'second parsed)) real-body)
                           real-body))
           ;; The LET's own frame is pushed after this walk; the walk sees it here, so an
           ;; environment macro in the body is expanded as it will be at code generation.
           (mc (multiple-value-list
                (let ((*lexical-decl-frames*
                        (if sequential-p *lexical-decl-frames*
                            (%push-decl-frame :let binding-info body)))
                      (*fmc-frames-trusted* (not sequential-p)))
                  (find-mutated-and-captured-vars scan-forms (mapcar #'var-name var-names)))))
           (mutated (first mc))
           (captured (second mc))
           (needs-boxing (progn (%struct-let-census var-names scan-forms mutated captured)
                                (%strings-in-both mutated captured)))
           (*let-float-range-inits* (%let-float-range-inits binding-info sequential-p mutated))
           (*let-int-range-inits* (%let-int-range-inits binding-info sequential-p mutated))
           (*let-proven-type-inits* (%let-proven-type-inits binding-info sequential-p mutated))
           ;; A counting loop's variable becomes a declared bounded integer
           ;; when its %INDUCTION claim holds (see %INDUCTION-RANGE). Before
           ;; anything below reads the declarations.
           (bounded-candidate (%bounded-loop-candidate body binding-info real-body
                                                       sequential-p))
           (resolved (multiple-value-list
                      (%resolve-induction-declarations body binding-info real-body
                                                       mutated sequential-p captured)))
           (body (first resolved))
           (*induction-overflow-exits* (append (second resolved)
                                               *induction-overflow-exits*))
           ;; An assigned variable whose init and every assigned value stay in
           ;; one integer range is declared that type (see
           ;; %ASSIGNED-BINDING-DECLARATIONS), before anything below reads the
           ;; declarations.
           (*avt-wide-step-vars* (list nil))
           (avt (multiple-value-list
                 (%assigned-binding-declarations binding-info body real-body mutated
                                                 captured sequential-p)))
           (guard-split (%maybe-guard-split (car *avt-wide-step-vars*) bindings body real-body
                                            sequential-p boolean-tail))
           (guard-throw (when guard-split (throw '%let-guard-split guard-split)))
           (body (if (first avt) (cons `(declare ,@(first avt)) body) body))
           (body (let ((sum-vars (%sum-var-fixnum-declarations
                                  binding-info sequential-p body real-body
                                  mutated captured needs-boxing)))
                   (if sum-vars (cons `(declare (type fixnum ,@sum-vars)) body) body)))
           (binding-info (if (second avt)
                             (mapcar (lambda (b)
                                       (let ((lo (assoc (first b) (second avt) :test #'eq)))
                                         (if lo (list* (first b) (cdr lo) (cddr b)) b)))
                                     binding-info)
                             binding-info))
           (body (let ((u64 (%u64-slot-binding-names binding-info body scan-forms
                                                     mutated captured)))
                   (if u64 (cons `(declare (type (unsigned-byte 64) ,@u64)) body) body)))
           (inferred-floats (and (not sequential-p)
                                 (multiple-value-list
                                  (%float-binding-names binding-info body real-body
                                                        mutated captured))))
           (raw-plan (%raw-array-plan binding-info body real-body
                                      mutated captured no-raw))
           (*raw-array-plan* (append raw-plan *raw-array-plan*))
           (*raw-array-backings* (append (mapcar #'second raw-plan)
                                         *raw-array-backings*))
           ;; Separate
           (special-bindings (remove-if-not #'third binding-info))
           (lexical-bindings (remove-if #'third binding-info))
           ;; Long-rep candidates: fixnum-declared plain lexicals whose slot can
           ;; hold a raw Int64 instead of a boxed Fixnum. Requires: not special,
           ;; not captured by any closure (env capture loads the slot as an
           ;; object reference), and a fixnum-typed init so the initial store is
           ;; well-typed. Mutation is fine: compile-setq has an Int64-slot
           ;; path. References in boxed contexts re-box via Fixnum.Make; native
           ;; contexts (compare/arith/aref index) read the slot directly, which
           ;; is what removes the per-iteration box/unbox from loop counters.
           ;; A binding declared with a bounded integer type inside int64,
           ;; (UNSIGNED-BYTE 32) say, is promoted the same way: every value the
           ;; declaration admits fits the slot. Its TIGHT range stays recorded
           ;; (EXTRACT-SMALL-INT-LOCALS) and is what EXPR-INT-RANGE answers for
           ;; it, so a product of two such variables still has to be proven to
           ;; fit before it is computed raw.
           (fx-exact-names (extract-fixnum-locals body))
           (fx-decl-names (append fx-exact-names
                                  (mapcar #'car (extract-small-int-locals body))))
           (fx-rep-names
             (when fx-decl-names
               (loop with earlier = '()
                     for b in binding-info
                     for nm = (var-name (first b))
                     when (and (not (third b))
                               (second b)
                               (member nm fx-decl-names :test #'string=)
                               (not (member nm captured :test #'string=))
                               ;; The declaration covers the stored value, so
                               ;; an init that is right only modulo 2^64 is
                               ;; enough here. COMPILE-EXPR-TO-LONG lowers it
                               ;; with a proof or an overflow check anyway.
                               (or (member nm (%avt-declared-names (first avt)) :test #'string=)
                                   (if (and sequential-p (symbolp (second b))
                                            (assoc (var-name (second b)) earlier
                                                   :test #'string=))
                                       ;; A LET* init naming an earlier sibling
                                       ;; reads that sibling's slot.
                                       (cdr (assoc (var-name (second b)) earlier
                                                   :test #'string=))
                                       (fixnum-wrap-typed-p (second b)))
                                   ;; A word half computed from an (unsigned-byte
                                   ;; 64) in the 64-bit lane (COMPILE-INT-SLOT-INIT).
                                   ;; Parallel LET only: the init is planned in the
                                   ;; scope it is evaluated in.
                                   (and (not sequential-p)
                                        (%u64-low-bits-plan (second b)) t)
                                   ;; An init of unknown type (a parameter without a
                                   ;; declaration, the START of a LOOP FOR I OF-TYPE FIXNUM)
                                   ;; for a variable the body reads in native integer positions:
                                   ;; the slot takes the unboxed init (a non-fixnum value
                                   ;; signals there, as the declaration says it must), and the
                                   ;; counter stops being a Fixnum made per iteration.
                                   (and (second b)
                                        (or (symbolp (second b))
                                            ;; A compound init of a variable declared exactly
                                            ;; FIXNUM: the slot takes the checked unbox of the
                                            ;; value, which signals the declaration's TYPE-ERROR
                                            ;; for a non-fixnum, as the binding check would.
                                            (and (consp (second b))
                                                 (member nm fx-decl-names :test #'string=)))
                                        (%native-int-use-p (first b) real-body))))
                       collect nm into acc
                       and do (push (cons nm t) earlier)
                     else do (push (cons nm nil) earlier)
                     finally (return acc))))
           ;; The same slot promotion WITHOUT a fixnum declaration: a binding
           ;; whose init has a statically proven int64 range (EXPR-INT-RANGE).
           ;; crc-division-step's (let ((new-rmdr (logior bit (* rmdr 2)))) ...)
           ;; is the motivating case: its init is already computed with native
           ;; int64 ops and then boxed only to be unboxed again by the body.
           ;;
           ;; The proven range is also recorded in *small-int-locals* for the
           ;; body (INFER-SMALL-INT-BINDINGS uses the same predicate), and
           ;; EXPR-INT-RANGE consults that TIGHT range before the full-int64
           ;; *long-locals* clause, so promoting the slot never widens the
           ;; bounds a surrounding (* x y) is proven against.
           (range-rep-names
             (unless sequential-p
               ;; Parallel LET only. Its inits are evaluated in the enclosing
               ;; scope, which is exactly the environment EXPR-INT-RANGE sees
               ;; here. A LET*'s later inits are not: they see the earlier
               ;; siblings' bindings, so a range proved here could belong to an
               ;; outer variable of the same name: the same trap the native
               ;; decimal slots hit, where a LET*'s sibling init was declared
               ;; Decimal on the strength of an enclosing binding's type.
               (loop for b in binding-info
                     for nm = (var-name (first b))
                     when (and (not (third b))
                               ;; Compound init, or a variable already in a raw
                               ;; slot. Another atom costs nothing to store boxed,
                               ;; so promoting it only adds Fixnum.Make to every
                               ;; generic read.
                               (or (consp (second b))
                                   (native-slot-p (second b) (cstate-long-locals)))
                               (not (member nm fx-rep-names :test #'string=))
                               (not (member nm captured :test #'string=))
                               (not (member nm needs-boxing :test #'string=))
                               ;; Mutation excluded: an Int64 slot cannot hold a
                               ;; bignum, and proving that every SETQ stays in
                               ;; range needs the environment at each setq site,
                               ;; which is not available here. (This is also why
                               ;; INFER-SMALL-INT-BINDINGS drops mutated vars.)
                               (not (member nm mutated :test #'string=))
                               ;; Pay only where it pays: the body must read the
                               ;; variable in a native integer position, where
                               ;; the raw slot avoids an unbox. Otherwise the
                               ;; promotion is a pure loss (every generic read
                               ;; re-boxes).
                               (let ((r (expr-int-range (second b))))
                                 (and r (range-fits-int64-p r)))
                               (%native-int-use-p (first b) real-body))
                       collect nm)))
           (long-rep-names (append fx-rep-names range-rep-names))
           ;; Native-float-slot candidates: the r8/r4 analog of long-rep-names.
           ;; A double/single-float-declared plain lexical, not special, not
           ;; captured, with a float-typed init (so the initial native store is
           ;; well-typed). Its slot holds a raw double/float; the per-setq box in
           ;; numeric loops is eliminated (fft/mandelbrot accumulators).
           (dbl-decl-names (extract-double-float-locals body))
           (sgl-decl-names (extract-single-float-locals body))
           (double-rep-names
             (append
              (when dbl-decl-names
                (loop for b in binding-info
                      for nm = (var-name (first b))
                      when (and (not (third b)) (second b)
                                (member nm dbl-decl-names :test #'string=)
                                (not (member nm captured :test #'string=))
                                (double-float-typed-p (second b)))
                        collect nm))
              (mapcar #'var-name (second inferred-floats))))
           (single-rep-names
             (append
              (when sgl-decl-names
                (loop for b in binding-info
                      for nm = (var-name (first b))
                      when (and (not (third b)) (second b)
                                (member nm sgl-decl-names :test #'string=)
                                (not (member nm captured :test #'string=))
                                (single-float-typed-p (second b)))
                        collect nm))
              (mapcar #'var-name (first inferred-floats))))
           ;; Decimal-rep candidates: same rule as the float slots: declared
           ;; decimal, plain lexical, not captured, decimal-typed init.
           (dec-decl-names (extract-decimal-locals body))
           (decimal-rep-names
             (when dec-decl-names
               (loop for b in binding-info
                     for nm = (var-name (first b))
                     when (and (not (third b)) (second b)
                               (member nm dec-decl-names :test #'string=)
                               (not (member nm captured :test #'string=))
                               ;; Strong trigger only: a bare decimal literal init is
                               ;; still on the standard tower, and a sibling init
                               ;; in a LET* does not see this LET's declarations,
                               ;; so a weak test would declare a Decimal slot for
                               ;; a value that arrives as a rational.
                               (or (decimal-literal-p (second b))
                                   (decimal-strong-typed-p (second b))))
                       collect nm)))
           ;; The remaining name-keyed type declaration of this body, needed by
           ;; the LET* loop for the same reason the four above are.
           (chr-decl-names (extract-character-locals body))
           ;; Character-rep candidates: same rule again, with CHARACTER-TYPED-P
           ;; as the init test. That predicate is deliberately narrow -- it wants
           ;; an init whose CODE is reachable, not merely an init that is a
           ;; character -- because the whole point of the slot is to hold the
           ;; code, and an init that can only produce a LispChar would just move
           ;; the unwrapping to the binding.
           (char-rep-names
             (when chr-decl-names
               (loop for b in binding-info
                     for nm = (var-name (first b))
                     when (and (not (third b)) (second b)
                               (member nm chr-decl-names :test #'string=)
                               (not (member nm captured :test #'string=))
                               (character-typed-p (second b)))
                       collect nm)))
           ;; (unsigned-byte 64) slots: declared so, plain lexical, not
           ;; captured, with an init. The slot holds the value's bits; the
           ;; init and every assignment are checked to be an (unsigned-byte
           ;; 64) on the way in (COMPILE-AS-U64-BITS). Not under the in-process
           ;; debugger's frame recording, which has no entry for these bits.
           (u64-decl-names (and (not *emit-frame-locals*)
                                (extract-u64-locals body)))
           (u64-rep-names
             (when u64-decl-names
               (loop for b in binding-info
                     for nm = (var-name (first b))
                     when (and (not (third b)) (second b)
                               (member nm u64-decl-names :test #'string=)
                               (not (member nm captured :test #'string=)))
                       collect nm)))
           ;; DOTCL-SIMD pack slots, (NAME . KIND): declared a pack type, plain
           ;; lexical, not captured, with an init known to be a pack of KIND.
           (simd-decls (and (not *emit-frame-locals*)
                            (extract-simd-locals body)))
           (simd-rep
             (when simd-decls
               (loop for b in binding-info
                     for nm = (var-name (first b))
                     for d = (assoc nm simd-decls :test #'string=)
                     when (and d (not (third b)) (second b)
                               (not (member nm captured :test #'string=))
                               (simd-typed-init-p (second b) (cdr d)))
                       collect d)))
           (simd-rep-names (mapcar #'car simd-rep)))
      ;; Build new locals alist
      (let* ((new-local-entries
               (mapcar (lambda (b)
                         (cons (first b) (fourth b)))
                       lexical-bindings))
             (init-instrs '())
             (bind-instrs '())
             ;; LET* only: (INSTRUCTIONS . SYMBOL) for each special binding, in
             ;; reverse source order. Everything up to and including that
             ;; symbol's DynamicBindings.Push is in INSTRUCTIONS; whatever the
             ;; loop emits afterwards belongs INSIDE the region that pops it.
             ;; See %WRAP-SPECIAL-POP.
             (bind-segments '())
             (special-bindings '())
             (special-syms '()))
        ;; For let (not let*): evaluate all inits in old scope first
        (if (not sequential-p)
            ;; Let: evaluate all inits, store to temp locals (only when the
            ;; binding routes through a special-var Push or a boxed array).
            ;; Plain lexical, non-boxed bindings store the init result directly
            ;; into the final binding key: no temp needed.
            (let ((temp-keys
                    (mapcar (lambda (b)
                              (let ((var (first b))
                                    (is-special (third b)))
                                (if (or is-special
                                        (member (var-name var) needs-boxing
                                                :test #'string=))
                                    (gen-local "INIT")
                                    nil)))
                            binding-info)))
              ;; Evaluate inits in old scope: inits bind a single value:
              ;; never in tail position and never in MV context.
              (loop for b in binding-info
                    for tk in temp-keys
                    do (let* ((init-form (second b))
                              (key (fourth b))
                              (nm (var-name (first b)))
                              (nfk (cond ((member nm double-rep-names :test #'string=) :double)
                                         ((member nm single-rep-names :test #'string=) :single)
                                         (t nil))))
                         (cond
                           ((member nm long-rep-names :test #'string=)
                             ;; Long-rep lexical: raw Int64 slot, init lowered
                             ;; to a raw long (still in the OLD scope).
                             (setf init-instrs
                                   (append init-instrs
                                           `((:declare-local ,key "Int64")
                                             ,@(let ((*slot-init-checked* (and init-form
                                                                       (or (symbolp init-form)
                                                                           (and (consp init-form)
                                                                                (member nm fx-decl-names :test #'string=)))
                                                                       (not (fixnum-wrap-typed-p init-form)))))
                                                 (compile-int-slot-init init-form))
                                             (:stloc ,key)
                                             ,@(%local-var-marker key (first b) :long)))))
                           (nfk
                             ;; Native float rep: raw r8/r4 slot, init lowered
                             ;; to a native float (still in the OLD scope).
                             (setf init-instrs
                                   (append init-instrs
                                           `((:declare-local ,key ,(ecase nfk (:double "Double") (:single "Single")))
                                             ,@(compile-float-native-value init-form nfk)
                                             (:stloc ,key)
                                             ,@(%local-var-marker key (first b) nfk)))))
                           ((member nm decimal-rep-names :test #'string=)
                             ;; Native decimal rep: raw System.Decimal slot.
                             (setf init-instrs
                                   (append init-instrs
                                           `((:declare-local ,key "Decimal")
                                             ,@(compile-decimal-native-value init-form)
                                             (:stloc ,key)
                                             ,@(%local-var-marker key (first b) :decimal)))))
                           ((member nm char-rep-names :test #'string=)
                             ;; Native character rep: the slot holds the code.
                             (setf init-instrs
                                   (append init-instrs
                                           `((:declare-local ,key "Int64")
                                             ,@(compile-char-native-value init-form)
                                             (:stloc ,key)
                                             ,@(%local-var-marker key (first b) :char)))))
                           ((assoc nm simd-rep :test #'string=)
                            (let ((kind (cdr (assoc nm simd-rep :test #'string=))))
                              (setf init-instrs
                                    (append init-instrs
                                            `((:declare-local ,key ,(%simd-local-type kind))
                                              ,@(compile-simd-local-value init-form kind)
                                              (:stloc ,key)
                                              ,@(when *emit-source-lines*
                                                  `((:local-var ,key ,nm))))))))
                           ((member nm u64-rep-names :test #'string=)
                             ;; (unsigned-byte 64) rep: the slot holds the bits.
                             (setf init-instrs
                                   (append init-instrs
                                           `((:declare-local ,key "Int64")
                                             ,@(compile-as-u64-bits init-form)
                                             (:stloc ,key)
                                             ,@(when *emit-source-lines*
                                                 `((:local-var ,key ,(var-name (first b)))))))))
                           (t
                             (let ((init-code
                                     (let ((*in-tail-position* nil)
                                           (*in-mv-context* nil))
                                       (%let-init-code key init-form))))
                               (if tk
                                   ;; Boxed / special: route via temp; bind-instrs
                                   ;; will consume it in the new scope.
                                   (setf init-instrs
                                         (append init-instrs
                                                 `((:declare-local ,tk "LispObject")
                                                   ,@init-code
                                                   (:stloc ,tk))))
                                   ;; Plain lexical: declare the final key here and
                                   ;; stloc directly. The new scope's *locals*
                                   ;; entry already points at this key, so no
                                   ;; further bind-instr is needed for this var.
                                   ;; Under debug, name this user lexical for the PDB.
                                   (setf init-instrs
                                         (append init-instrs
                                                 `((:declare-local ,key "LispObject")
                                                   ,@init-code
                                                   (:stloc ,key)
                                                   ,@(%local-var-marker key (first b)))))))))))
              ;; Now bind in new scope
              ;; Filter *boxed-vars* to remove names being rebound as non-boxed
              ;; %strings-minus, not SET-DIFFERENCE :test #'string=: both
              ;; operands are name strings and the result is only used as a
              ;; membership set below, so the required-only helper (typed direct
              ;; delegate) gives the same answer without the variadic :test XEP
              ;; on this per-LET path. Same rationale as params-needs-boxing.
              (let* ((non-boxed-names (%strings-minus
                                       (mapcar #'var-name var-names)
                                       needs-boxing))
                     ;; A binding that is not boxed hides an outer boxed binding of the same
                     ;; variable; a same-named variable of another package is not that variable.
                     (filtered-boxed (remove-if
                                      (lambda (x)
                                        (some (lambda (v)
                                                (and (member (var-name v) non-boxed-names :test #'string=)
                                                     (%boxed-entry-matches-p x v)))
                                              var-names))
                                      (cstate-boxed-vars)))
                     ;; Remove declared-specials from *locals* so references use dynamic binding
                     (*cstate* (cstate-with *cstate*
                                 +cs-locals+
                                 (remove-locals-shadowed-by
                                  declared-specials
                                  (append new-local-entries (cstate-locals)))
                                 +cs-boxed-vars+
                                 (append
                                  (mapcar (lambda (name)
                                            (find name var-names
                                                  :key #'var-name :test #'string=))
                                          needs-boxing)
                                  filtered-boxed)))
                     (*specials* all-specials)
                     ;; Shadow symbol-macros for variables being bound by this let
                     (*symbol-macros* (remove-if
                                       (lambda (entry)
                                         (member (var-name (car entry))
                                                 (mapcar #'var-name var-names)
                                                 :test #'string=))
                                       *symbol-macros*))
                     ;; Native-representation slots for the body, recorded by SLOT
                     ;; KEY. Nothing has to be dropped for the names this LET
                     ;; rebinds: those bindings own different slots, so a
                     ;; reference resolving to one of them is simply not in the
                     ;; table (see NATIVE-SLOT-P).
                     (*cstate*
                       (cstate-with *cstate*
                         +cs-long-locals+
                         (append (binding-keys-named binding-info long-rep-names)
                                 (cstate-long-locals))
                         +cs-native-double-locals+
                         (append (unless sequential-p
                                   (%nonneg-double-keys binding-info double-rep-names mutated))
                                 (binding-keys-named binding-info double-rep-names)
                                 (cstate-native-double-locals))
                         +cs-native-single-locals+
                         (append (binding-keys-named binding-info single-rep-names)
                                 (cstate-native-single-locals))
                         +cs-native-decimal-locals+
                         (append (binding-keys-named binding-info decimal-rep-names)
                                 (cstate-native-decimal-locals))
                         +cs-native-char-locals+
                         (append (binding-keys-named binding-info char-rep-names)
                                 (cstate-native-char-locals))
                         +cs-u64-locals+
                         (append (binding-keys-named binding-info u64-rep-names)
                                 (cstate-u64-locals))
                         +cs-simd-locals+
                         (append (loop for b in binding-info
                                       for d = (assoc (var-name (first b)) simd-rep
                                                      :test #'string=)
                                       when d collect (cons (fourth b) (cdr d)))
                                 (cstate-simd-locals)))))
                ;; Declare and store each binding. Plain lexical bindings (tk
                ;; is nil) were already finalized in init-instrs and need no
                ;; bind-instr here.
                (loop for b in binding-info
                      for tk in temp-keys
                      do (let ((var (first b))
                               (is-special (third b))
                               (key (fourth b)))
                           (cond
                             (is-special
                              (push var special-syms)
                              (push (cons var `((:ldloc ,tk))) special-bindings))
                             ((member (var-name var) needs-boxing :test #'string=)
                              (setf bind-instrs
                                    (append bind-instrs
                                            (if (%typed-cell-binding-p var body)
                                                (emit-long-box-create key (list (list :ldloc tk)) var)
                                                (emit-box-create key (list (list :ldloc tk)) var)))))
                             (t
                              ;; Plain lexical: already initialized in
                              ;; init-instrs via direct stloc to key.
                              nil))))
                (setf bind-instrs
                      (append bind-instrs
                              (%special-push-instrs (nreverse special-bindings))))
                ;; Compile body: inherits outer *in-tail-position*.
                ;; But when we have special bindings, the body is wrapped in a
                ;; try/finally (to Pop on exit), so self-TCO's raw `br` to the
                ;; loop label outside the try would produce invalid IL. Flag
                ;; *in-try-block* suppresses TCO branch generation in that case
                ;; while still allowing MV propagation through tail position.
                (let ((let-bound-names (mapcar (lambda (b) (var-name (first b)))
                                               binding-info)))
                  (return-from %let-plan
                    (%let-plan-result
                     :let
                     (list *cstate* *specials* *symbol-macros*)
                     (list bounded-candidate)
                     (list real-body body binding-info let-bound-names
                           needs-boxing mutated special-syms nil
                           boolean-tail)
                     (lambda (body-instrs)
                       (compile-let-with-specials
                        init-instrs bind-instrs body-instrs
                        (reverse special-syms)))
                     raw-plan)))))
            ;; Let*: sequential binding: incrementally extend *locals*
            (let ((*specials* all-specials)
                  (*symbol-macros* *symbol-macros*)
                  ;; The name-keyed type tables move with *LOCALS*. A binding
                  ;; type declaration in this LET*'s body starts applying at the
                  ;; binding it names (CLHS 3.3.4), so it covers every LATER init
                  ;; in the same LET*; and a name this LET* binds without such a
                  ;; declaration is a different variable from the outer one, so
                  ;; the outer entry has to stop applying. Before this, neither
                  ;; half held between siblings -- the tables were established
                  ;; only on the way into the BODY -- so (LET* ((X ..) (Y ..)
                  ;; (LEN (+ (* X X) (* Y Y)))) (DECLARE (DOUBLE-FLOAT X Y LEN))
                  ;; ..) compiled its multiplies on the generic path, and the
                  ;; same LET* rebinding a declared name as another type could
                  ;; read the new binding through the old declaration.
                  ;; Rebound here because the loop below SETFs them.
                  (*fixnum-locals* *fixnum-locals*)
                  (*character-locals* *character-locals*)
                  (*double-float-locals* *double-float-locals*)
                  (*single-float-locals* *single-float-locals*)
                  (*decimal-locals* *decimal-locals*)
                  ;; Extended/shadowed incrementally as bindings are processed
                  ;; so each init sees exactly the earlier siblings' slots.
                  (*cstate* *cstate*)
                  ;; The names bound so far, for a macro expanded in a later init form.
                  (outer-earlier-vars *let*-earlier-vars*)
                  (*let*-earlier-vars* *let*-earlier-vars*))
              ;; Bind one at a time; compile init THEN extend scope
              (loop for b in binding-info
                    for earlier on binding-info
                    do (setf *let*-earlier-vars*
                             (append (reverse (mapcar (function first)
                                                      (ldiff binding-info earlier)))
                                     outer-earlier-vars))
                    do (let ((var (first b))
                             (init-form (second b))
                             (is-special (third b))
                             (key (fourth b)))
                           (if is-special
                               (let ((tmp (gen-local "SPLTMP")))
                                 (xref-record-use :binds var)
                                 (push var special-syms)
                                 ;; A dynamic binding carries no lexical type
                                 ;; declaration, and from here on this name does
                                 ;; not name the outer lexical either.
                                 (step-let*-type-locals (var-name var)
                                                        nil nil nil nil nil)
                                 ;; Shadow any symbol-macro with this name
                                 (setf *symbol-macros*
                                       (remove var *symbol-macros*
                                               :key #'car :test #'eq))
                                 (setf bind-instrs
                                       (append bind-instrs
                                               `((:declare-local ,tmp "LispObject")
                                                 ;; Init forms bind a single value
                                                 ,@(let ((*in-tail-position* nil)
                                                         (*in-mv-context* nil))
                                                     (if init-form
                                                         (compile-expr init-form)
                                                         (emit-nil)))
                                                 (:stloc ,tmp)
                                                 ,@(compile-sym-lookup var)
                                                 (:castclass "Symbol")
                                                 (:ldloc ,tmp)
                                                 (:call "DynamicBindings.Push"))))
                                 ;; Close the segment here: this binding is now
                                 ;; live, and every later init form runs inside
                                 ;; the region whose cleanup pops it.
                                 (push (cons bind-instrs var) bind-segments)
                                 (setf bind-instrs '())
                                 (setf *cstate*
                                       (cstate-with *cstate*
                                         +cs-locals+
                                         (remove-locals-shadowed-by
                                          (list var) (cstate-locals)))))
                               ;; Lexical: compile init in current scope (not tail pos), then extend
                               (let* ((long-rep-p (or (member (var-name var) long-rep-names
                                                              :test #'string=)
                                                      (%let*-range-rep-p
                                                       b binding-info real-body
                                                       captured mutated needs-boxing
                                                       (append fx-rep-names
                                                               double-rep-names
                                                               single-rep-names
                                                               decimal-rep-names
                                                               char-rep-names
                                                               u64-rep-names
                                                               simd-rep-names))))
                                      (nfk (cond ((member (var-name var) double-rep-names :test #'string=) :double)
                                                 ((member (var-name var) single-rep-names :test #'string=) :single)
                                                 (long-rep-p nil)
                                                 (t (%let*-float-rep b binding-info real-body
                                                                     captured mutated needs-boxing
                                                                     body dbl-decl-names sgl-decl-names))))
                                      (nonneg-init-p (and (eq nfk :double) init-form
                                                          (not (member (var-name var) mutated
                                                                       :test #'string=))
                                                          (%double-nonneg-p init-form)))
                                      (dec-rep-p (member (var-name var) decimal-rep-names
                                                         :test #'string=))
                                      (chr-rep-p (member (var-name var) char-rep-names
                                                         :test #'string=))
                                      (u64-rep-p (member (var-name var) u64-rep-names
                                                         :test #'string=))
                                      (simd-kind (cdr (assoc (var-name var) simd-rep
                                                             :test #'string=)))
                                      (init-code (cond
                                                   (long-rep-p
                                                    ;; Checked as in the LET branch above; at
                                                    ;; safety 0 the declaration is trusted.
                                                    (let ((*slot-init-checked*
                                                            (and init-form
                                                                 (or (symbolp init-form)
                                                                     (member (var-name var) fx-decl-names
                                                                             :test #'string=))
                                                                 (not (compiling-at-safety-0-p))
                                                                 (not (fixnum-wrap-typed-p init-form)))))
                                                      (compile-expr-to-long init-form)))
                                                   (nfk (compile-float-native-value init-form nfk))
                                                   (dec-rep-p (compile-decimal-native-value init-form))
                                                   (chr-rep-p (compile-char-native-value init-form))
                                                   (u64-rep-p (compile-as-u64-bits init-form))
                                                   (simd-kind (compile-simd-local-value init-form simd-kind))
                                                   (t (let ((*in-tail-position* nil)
                                                            (*in-mv-context* nil))
                                                        (%let-init-code key init-form)))))
                                      ;; The range INFER-SMALL-INT-BINDINGS gives
                                      ;; this binding for the body, computed in the
                                      ;; init's own scope so the later inits of this
                                      ;; LET* can use it too.
                                      (init-range
                                        (and init-form
                                             (not (or (member (var-name var) long-rep-names
                                                              :test #'string=)
                                                      nfk dec-rep-p chr-rep-p u64-rep-p simd-kind))
                                             (not (member (var-name var) needs-boxing
                                                          :test #'string=))
                                             (not (member (var-name var) mutated
                                                          :test #'string=))
                                             (let ((r (expr-int-range init-form)))
                                               (and r (range-fits-int64-p r) r)))))
                                 ;; Extend scope for subsequent bindings and body
                                 (setf *cstate*
                                       (cstate-with *cstate* +cs-locals+
                                                    (acons var key (cstate-locals))))
                                 (when init-range
                                   (setf *cstate*
                                         (cstate-with *cstate* +cs-small-int-locals+
                                                      (acons key init-range
                                                             (cstate-small-int-locals)))))
                                 ;; ...and the name-keyed type tables with it, so a
                                 ;; later init in this same LET* sees this
                                 ;; binding's declaration (CLHS 3.3.4) and stops
                                 ;; seeing an outer one this binding shadows.
                                 (step-let*-type-locals (var-name var)
                                                        fx-decl-names chr-decl-names
                                                        dbl-decl-names
                                                        sgl-decl-names
                                                        dec-decl-names)
                                 ;; Native-representation slots for subsequent
                                 ;; inits/body, recorded by slot key. A non-native
                                 ;; rebinding needs no removal: it owns a
                                 ;; different key, and references to it resolve
                                 ;; there (see NATIVE-SLOT-P).
                                 (when long-rep-p
                                   (setf *cstate*
                                         (cstate-with *cstate* +cs-long-locals+
                                                      (cons key (cstate-long-locals)))))
                                 (when (eq nfk :double)
                                   (setf *cstate*
                                         (cstate-with *cstate* +cs-native-double-locals+
                                                      (cons key (cstate-native-double-locals)))))
                                 ;; A double never assigned and bound to a form that cannot be
                                 ;; negative is noted, so (SQRT var) is a double (%DOUBLE-NONNEG-P).
                                 (when (and (eq nfk :double) nonneg-init-p)
                                   (setf *cstate*
                                         (cstate-with *cstate* +cs-native-double-locals+
                                                      (cons (cons :nonneg key)
                                                            (cstate-native-double-locals)))))
                                 (when (eq nfk :single)
                                   (setf *cstate*
                                         (cstate-with *cstate* +cs-native-single-locals+
                                                      (cons key (cstate-native-single-locals)))))
                                 (when dec-rep-p
                                   (setf *cstate*
                                         (cstate-with *cstate* +cs-native-decimal-locals+
                                                      (cons key (cstate-native-decimal-locals)))))
                                 (when chr-rep-p
                                   (setf *cstate*
                                         (cstate-with *cstate* +cs-native-char-locals+
                                                      (cons key (cstate-native-char-locals)))))
                                 (when u64-rep-p
                                   (setf *cstate*
                                         (cstate-with *cstate* +cs-u64-locals+
                                                      (cons key (cstate-u64-locals)))))
                                 (when simd-kind
                                   (setf *cstate*
                                         (cstate-with *cstate* +cs-simd-locals+
                                                      (acons key simd-kind (cstate-simd-locals)))))
                                 ;; Shadow any symbol-macro with this name
                                 (setf *symbol-macros*
                                       (remove var *symbol-macros*
                                               :key #'car :test #'eq))
                                 (if (member (var-name var) needs-boxing :test #'string=)
                                     (progn
                                       (setf *cstate*
                                             (cstate-with *cstate* +cs-boxed-vars+
                                                          (cons var (cstate-boxed-vars))))
                                       (setf bind-instrs
                                             (append bind-instrs
                                                     (if (%typed-cell-binding-p var body)
                                                         (emit-long-box-create key init-code var)
                                                         (emit-box-create key init-code var)))))
                                     (progn
                                       ;; Remove from boxed-vars to shadow outer boxed binding (e.g. labels)
                                       (when (boxed-var-p var)
                                         (setf *cstate*
                                               (cstate-with *cstate* +cs-boxed-vars+
                                                            (remove var (cstate-boxed-vars)
                                                                    :test (lambda (v x) (%boxed-entry-matches-p x v))))))
                                       (setf bind-instrs
                                             (append bind-instrs
                                                     `((:declare-local ,key
                                                        ,(cond (long-rep-p "Int64")
                                                               ((eq nfk :double) "Double")
                                                               ((eq nfk :single) "Single")
                                                               (dec-rep-p "Decimal")
                                                               ;; A character code, at the
                                                               ;; same width the comparison
                                                               ;; path uses.
                                                               (chr-rep-p "Int64")
                                                               ;; (unsigned-byte 64) bits.
                                                               (u64-rep-p "Int64")
                                                               (simd-kind (%simd-local-type simd-kind))
                                                               (t "LispObject")))
                                                       ,@init-code
                                                       (:stloc ,key)
                                                       ,@(%local-var-marker
                                                          key var
                                                          (cond (long-rep-p :long)
                                                                (dec-rep-p :decimal)
                                                                (chr-rep-p :char)
                                                                (t nfk))))))))))))
              ;; Remove declared-specials from *locals* so body references use dynamic binding
              ;; Body inherits outer *in-tail-position*; TCO branches
              ;; are suppressed via *in-try-block* when special-syms
              ;; introduce a try/finally (see parallel-let branch).
              (let ((let-bound-names (mapcar (lambda (b) (var-name (first b)))
                                             binding-info)))
                (return-from %let-plan
                  (%let-plan-result
                   :let*
                   (list *specials* *symbol-macros* *fixnum-locals* *character-locals*
                         *double-float-locals* *single-float-locals* *decimal-locals*
                         *cstate*)
                   nil
                   (list real-body body binding-info let-bound-names
                         needs-boxing mutated special-syms declared-specials
                         boolean-tail t)
                   (lambda (body-instrs)
                     (%compile-let-star-specials
                      bind-segments bind-instrs body-instrs))
                   raw-plan)))))))))

(defun %let*-range-rep-p (b binding-info real-body captured mutated needs-boxing
                          other-rep-names)
  "Whether the LET* binding B gets a raw Int64 slot on the strength of its init's
   proven range: the RANGE-REP-NAMES promotion of a parallel LET, decided here
   one binding at a time because only now does the init see exactly the earlier
   siblings' bindings (EXPR-INT-RANGE answers for the current scope).

   Same conditions as the parallel LET, with one addition: an init that is a
   variable already held in a raw Int64 slot qualifies too, since copying it
   raw costs nothing while storing it boxed costs a Fixnum.Make. That is the
   SETF expansion's temp for a place argument that is itself a native variable.
   The native use is looked for in the later inits as well as the body."
  (let ((var (first b)) (init (second b)))
    (and (not (third b))
         init
         (let ((nm (var-name var)))
           (and (not (member nm other-rep-names :test #'string=))
                (not (member nm captured :test #'string=))
                (not (member nm needs-boxing :test #'string=))
                (not (member nm mutated :test #'string=))))
         (or (consp init)
             (native-slot-p init (cstate-long-locals)))
         (%native-int-use-p var (append (mapcar #'second
                                                (cdr (member b binding-info :test #'eq)))
                                        real-body))
         (let ((r (expr-int-range init)))
           (and r (range-fits-int64-p r))))))

(defun %u64-slot-binding-names (binding-info body forms mutated captured)
  "The variables to declare (UNSIGNED-BYTE 64): undeclared, unassigned, not
   captured, bound to a read of a structure slot declared so, and read in FORMS
   only as a direct operand of the operators the 64-bit lane computes, so that
   holding the bits never costs a box at a use."
  (loop for b in binding-info
        for v = (first b)
        for nm = (var-name v)
        when (and (not (third b))
                  (or (consp (second b))
                      (and (symbolp (second b)) (u64-native-local-p (second b))))
                  (not *emit-frame-locals*)
                  (not (member nm mutated :test #'string=))
                  (not (member nm captured :test #'string=))
                  (%avt-var-only-wide-declared-p v body)
                  (= 1 (count nm binding-info
                              :key (lambda (x) (var-name (first x))) :test #'string=))
                  (or (and (consp (second b))
                           (not (%avt-var-declared-p v body))
                           (%u64-struct-slot-ref (second b)))
                      (and (symbolp (second b)) (u64-native-local-p (second b))))
                  (%u64-lane-uses-only-p v forms))
          collect v))

(defun %avt-var-only-wide-declared-p (var body)
  "True when the leading declarations of BODY say nothing about VAR's type, or
   only that it is an integer of no stated upper bound (INTEGER, UNSIGNED-BYTE,
   (INTEGER 0), SIGNED-BYTE): a type every (unsigned-byte 64) value belongs to, so
   a variable bound to such a value can hold it as the word it is."
  (dolist (form body t)
    (unless (and (consp form) (eq (car form) 'declare)) (return t))
    (dolist (d (cdr form))
      (when (and (consp d)
                 (not (member (car d) '(ignore ignorable dynamic-extent inline
                                        notinline optimize ftype))))
        (let ((vars (if (eq (car d) 'type) (cddr d) (cdr d)))
              (type (if (eq (car d) 'type) (cadr d) (car d))))
          (when (and (member var vars :test #'eq)
                     (not (or (member type '(integer unsigned-byte signed-byte))
                              (and (consp type) (eq (car type) 'integer)
                                   (member (cadr type) '(* 0)) (null (cddr type)))
                              (and (consp type) (eq (car type) 'integer)
                                   (eql (cadr type) 0) (member (caddr type) '(* nil))))))
            (return-from %avt-var-only-wide-declared-p nil)))))))

(defun %u64-lane-uses-only-p (var forms)
  "True when VAR occurs in FORMS, and only as a direct operand of LDB, LOGAND,
   LOGIOR, LOGXOR, ASH, +, -, * or MOD."
  (let ((total 0) (lane 0))
    (labels ((walk (x)
               (cond ((eq x var) (incf total))
                     ((consp x)
                      (when (member (car x) '(ldb logand logior logxor ash + - * mod))
                        (do ((y (cdr x) (cdr y))) ((atom y))
                          (when (eq (car y) var) (incf lane))))
                      (do ((y x (cdr y))) ((atom y) (when (eq y var) (incf total)))
                        (walk (car y)))))))
      (walk forms))
    (and (> total 0) (= total lane))))

(defun %avt-bound-other-p (form var &optional allowed)
  "True when FORM names a variable the walk has bound other than VAR, or than the
   ones in ALLOWED (symbols whose declared range is known)."
  (cond ((symbolp form)
         (and form (not (eq form var)) (not (keywordp form))
              (not (member form *avt-real-vars* :test #'eq))
              (not (member form allowed :test #'eq))
              (let ((e (%avt-lookup-var form)))
                (and e (not (eq (cadr e) var))))))
        ((atom form) nil)
        ((eq (car form) 'quote) nil)
        ;; (ACCESSOR OBJECT) of a structure slot: its type is the slot's, whatever OBJECT is (a variable of
        ;; this LET declared a structure type, for one), so naming OBJECT does not make the value depend
        ;; on the type this walk is deciding.
        ((and (symbolp (car form)) (car form) (consp (cdr form)) (null (cddr form))
              (symbolp (cadr form)) (cadr form)
              (boundp '*struct-accessor-types*)
              (gethash (car form) *struct-accessor-types*)
              (not (local-function-entry (car form))))
         nil)
        (t (or (%avt-bound-other-p (car form) var allowed)
               (%avt-bound-other-p (cdr form) var allowed)))))

(defun %avt-mentions-any-p (form syms)
  "True when any of SYMS occurs in FORM."
  (cond ((null syms) nil)
        ((symbolp form) (and form (member form syms :test #'eq) t))
        ((atom form) nil)
        ((%quote-form-p form) (%quoted-data-find (lambda (a) (and a (symbolp a) (member a syms :test #'eq))) (cdr form)))
        (t (or (%avt-mentions-any-p (car form) syms) (%avt-mentions-any-p (cdr form) syms)))))

(defparameter +avt-binder-heads+
  '(let let* flet labels macrolet symbol-macrolet lambda function quote multiple-value-bind
    do do* dotimes dolist prog prog* loop destructuring-bind progv block tagbody the
    handler-case handler-bind restart-case catch unwind-protect locally)
  "Heads under which a variable named in an assigned value may mean something else.")

(defun %avt-inner-ranges ()
  "(SYM . (LO . HI)) for the variables bound inside the walked body whose declared
   integer range fits int64, innermost first. A counting variable of a DOTIMES
   (*AVT-NONNEG*) is at least 0 besides."
  (let ((map '()))
    (dolist (e *avt-scope* (nreverse map))
      (when (eq (car e) :var)
        (let* ((c (cddr e))
               (nn (and (vectorp c) (assoc (cadr e) *avt-nonneg* :test #'eq)
                        (eq (cdr (assoc (cadr e) *avt-nonneg* :test #'eq)) c)))
               (decl (and (vectorp c) (consp (svref c 1)) (not (svref c 3)) (svref c 1)))
               (r (cond ((and decl nn) (cons (max 0 (car decl)) (cdr decl)))
                        (decl decl)
                        (nn (cons 0 +int64-max+)))))
          (when (and r (range-fits-int64-p r)
                     (not (assoc (cadr e) map :test #'eq)))
            (push (cons (cadr e) r) map))
          (let ((rv (and (vectorp c) (assoc (cadr e) *avt-required-reals* :test #'eq))))
            (when (and rv (eq (cdr rv) c) (not (svref c 3))
                       (= 1 (length (svref c 2)))
                       (not (assoc (cadr e) map :test #'eq)))
              (push (cons (cadr e) :real) map))))))))

(defun %avt-expand-temps (form)
  "FORM with each uninterned variable of *AVT-TEMPS* (bound once, never assigned) in
   scope replaced by its init form, a PSETQ's temporaries by the values they hold."
  (cond ((and (symbolp form) form)
         (let* ((e (assoc form *avt-temps* :test #'eq))
                (scope (and e (%avt-lookup-var form))))
           (if (and e scope (eq (cddr scope) (third e))
                    (not (svref (third e) 3))
                    (= 1 (length (svref (third e) 2))))
               (let ((*avt-temps* (remove e *avt-temps* :test #'eq)))
                 (%avt-expand-temps (second e)))
               form)))
        ((atom form) form)
        ((eq (car form) 'quote) form)
        (t (cons (%avt-expand-temps (car form)) (%avt-expand-temps (cdr form))))))

(defun %avt-inner-float-vars (kind-fn)
  "(SYM . KIND) for the variables bound inside the walked body to a float: bound once, never
   assigned, with an init that KIND-FN (a function of the init, its inner variables read as
   declared) says is a :DOUBLE or :SINGLE. Outermost first, each taking the earlier ones as floats."
  (let ((out '()))
    (dolist (e (reverse *avt-scope*))
      (when (eq (car e) :var)
        (let* ((c (cddr e))
               (rec (and (vectorp c) (find c *avt-inits* :key #'third :test #'eq))))
          (when (and rec (eq (car rec) (cadr e))
                     (not (svref c 3)) (null (svref c 1))
                     (= 1 (length (svref c 2))))
            (let* ((*float-assumed* (append out *float-assumed*))
                   (init (%avt-rewrite-ranges (second rec) (%avt-inner-ranges)))
                   (k (and (not (eq init :reject)) (funcall kind-fn init))))
              (when k (push (cons (car rec) k) out)))))))
    (nreverse out)))

(defun %avt-rewrite-ranges (form map)
  "FORM with each variable of MAP written (THE (INTEGER LO HI) VAR), so the typed
   predicates see the declared range of a variable bound inside the walked body.
   :REJECT when FORM binds or quotes something the substitution could mistake."
  (cond ((null map) form)
        ((and (symbolp form) form)
         (let ((e (assoc form map :test #'eq)))
           (cond ((null e) form)
                 ((eq (cdr e) :real) `(%avt-real ,form))
                 (t `(the (integer ,(cadr e) ,(cddr e)) ,form)))))
        ((atom form) form)
        ((and (member (car form) '(let let*)) (consp (cdr form)) (listp (cadr form)))
         ;; A LET inside the value: its inits and body are rewritten unless one of its variables
         ;; hides a variable of MAP (then the name means something else inside, and the form is
         ;; left to the caller to refuse).
         (let ((bindings (cadr form)))
           (if (some (lambda (b) (let ((v (if (consp b) (car b) b)))
                                   (or (not (symbolp v)) (assoc v map :test #'eq))))
                     bindings)
               :reject
               (let ((new-bindings '()) (new-body '()))
                 (dolist (b bindings)
                   (let ((x (if (consp b)
                                (if (cdr b)
                                    (list (car b) (let ((r (%avt-rewrite-ranges (cadr b) map)))
                                                    (if (eq r :reject)
                                                        (return-from %avt-rewrite-ranges :reject)
                                                        r)))
                                    b)
                                b)))
                     (push x new-bindings)))
                 (dolist (f (cddr form))
                   (let ((x (if (and (consp f) (eq (car f) 'declare))
                                f
                                (%avt-rewrite-ranges f map))))
                     (when (eq x :reject) (return-from %avt-rewrite-ranges :reject))
                     (push x new-body)))
                 (list* (car form) (nreverse new-bindings) (nreverse new-body))))))
        ((and (symbolp (car form)) (member (car form) +avt-binder-heads+))
         :reject)
        (t (let ((out '()))
             (loop for tail = form then (cdr tail)
                   while (consp tail)
                   do (let ((x (if (eq tail form) (car tail) (%avt-rewrite-ranges (car tail) map))))
                        (when (eq x :reject) (return-from %avt-rewrite-ranges :reject))
                        (push x out)))
             (nreverse out)))))

(defun %float-siblings-assumed (binding-info)
  "The (VAR . KIND) *FLOAT-ASSUMED* entries for the other variables of the LET, as
   *FLOAT-SIBLING-ASSUMED* says: :ALL takes every variable whose init is a float."
  (cond ((null *float-sibling-assumed*) nil)
        ((eq *float-sibling-assumed* :all)
         (loop for b in binding-info
               for init = (second b)
               for k = (and (not (third b)) init
                            (cond ((single-float-typed-p init) :single)
                                  ((double-float-typed-p init) :double)))
               when k collect (cons (first b) k)))
        (t *float-sibling-assumed*)))

(defun %mutated-float-assignments-p (var kind binding-info forms)
  "T when every value FORMS assigns to VAR is a KIND float; shadowed names reject."
  (let ((values '())
        (ok t)
        (typed-p (if (eq kind :single) #'single-float-typed-p #'double-float-typed-p))
        (cells (let ((*avt-cells* nil))
                 (loop for b in binding-info
                       unless (third b)
                         collect (list* :var (first b)
                                        (%avt-cell (first b) nil nil t))))))
    (let ((completed
            (catch '%avt-abort
              (let ((*avt-cells* nil)
                    (*avt-scope* cells)
                    (*avt-go-watch* nil)
                    (*avt-budget* 200000)
                    (*avt-assignment-hook*
                      (lambda (sym val0)
                        (when (eq sym var)
                         (let* ((val (%avt-expand-temps val0))
                                (inner-floats (let ((*float-assumed* (append (%float-siblings-assumed binding-info) (cons (cons var kind) *float-assumed*))))
                                                ;; The variable being checked is taken to be of KIND here too: an inner
                                                ;; variable bound from it ((let ((d (- x mean))) (setq mean (+ mean d))))
                                                ;; is of that kind by the same induction as the assignment.
                                                (%avt-inner-float-vars
                                               (lambda (init)
                                                 (cond ((single-float-typed-p init) :single)
                                                       ((double-float-typed-p init) :double)))))))
                          (if (or (and (%avt-bound-other-p val var (append (mapcar #'car (%float-siblings-assumed binding-info))
                                                                           (mapcar #'car inner-floats)
                                                                           (mapcar #'car (%avt-inner-ranges))))
                                       (not (and (eq kind :double)
                                                 (%avt-double-contagion-p val var))))
                                  (let ((*float-assumed* (append inner-floats (%float-siblings-assumed binding-info)
                                                                 (cons (cons var kind)
                                                                       *float-assumed*)))
                                        (rewritten (%avt-rewrite-ranges val (%avt-inner-ranges))))
                                    ;; A value naming a variable bound inside the walk is read with
                                    ;; that variable's declared range; the plain form would take the
                                    ;; name for whatever the compiler sees outside.
                                    (not (or (cond ((not (%avt-mentions-any-p val (mapcar #'car (%avt-inner-ranges))))
                                                    (funcall typed-p val))
                                                   ((eq rewritten :reject) nil)
                                                   (t (funcall typed-p rewritten)))
                                             (and (eq kind :double)
                                                  (%avt-double-contagion-p val var))))))
                              (setf ok nil)
                              (push val values)))))))
                (%avt-body forms)
                t))))
      (and completed ok (not (null values))))))

(defun %inferred-float-kind (v init binding-info body mutated captured use-forms)
  "The undeclared float kind of V; an assigned one needs every value to match."
  (let ((nm (var-name v)))
    (and init
         (not (member nm captured :test #'string=))
         (not (%avt-var-declared-p v body))
         (= 1 (count nm binding-info
                     :key (lambda (x) (var-name (first x))) :test #'string=))
         (let ((kind (cond ((single-float-typed-p init) :single)
                           ((double-float-typed-p init) :double))))
           (and kind
                (or (not (member nm mutated :test #'string=))
                    (%mutated-float-assignments-p v kind binding-info use-forms))
                (%native-float-use-p v use-forms)
                kind)))))

(defvar *float-sibling-assumed* nil
  "(VAR . KIND) of the other variables of the LET being decided that are taken to be
   floats of that kind while a value assigned to one of them is checked.")

(defun %float-declared-siblings (binding-info body)
  "(VAR . KIND) for the variables of the LET declared DOUBLE-FLOAT or SINGLE-FLOAT whose init is
   a float of that kind (they are native floats whatever is inferred)."
  (let ((dbl (extract-double-float-locals body))
        (sgl (extract-single-float-locals body)))
    (loop for b in binding-info
          for nm = (var-name (first b))
          for init = (second b)
          for k = (and (not (third b)) init
                       (cond ((and (member nm dbl :test #'string=) (double-float-typed-p init)) :double)
                             ((and (member nm sgl :test #'string=) (single-float-typed-p init)) :single)))
          when k collect (cons (first b) k))))

(defun %float-binding-names (binding-info body real-body mutated captured)
  "The variables of a parallel LET to declare SINGLE-FLOAT and DOUBLE-FLOAT, as
   two values (see %INFERRED-FLOAT-KIND). A value assigned to one variable may read
   another of the same LET (zr and zi, cr): they are decided together, starting by
   taking every candidate to be a float and dropping the ones whose values then are not,
   until nothing changes, so that variables which only need each other stay."
  (let ((kinds '()))
    (dolist (b binding-info)
      (unless (third b)
        (let ((k (let ((*float-sibling-assumed* :all))
                   (%inferred-float-kind (first b) (second b) binding-info body
                                         mutated captured real-body))))
          (when k (push (cons (first b) k) kinds)))))
    ;; Confirm: each candidate again with only the survivors, and the variables
    ;; declared a float, assumed.
    (loop
      (let ((next (remove-if-not
                   (lambda (e)
                     (let* ((b (find (car e) binding-info :key #'first :test #'eq))
                            (*float-sibling-assumed*
                              (append (%float-declared-siblings binding-info body)
                                      (remove (car e) kinds :key #'car :test #'eq))))
                       (eq (%inferred-float-kind (first b) (second b) binding-info body
                                                 mutated captured real-body)
                           (cdr e))))
                   kinds)))
        (when (= (length next) (length kinds)) (return))
        (setq kinds next)))
    (let ((sgl '()) (dbl '()))
      (dolist (b binding-info)
        (let ((e (assoc (first b) kinds :test #'eq)))
          (when e
            (if (eq (cdr e) :single) (push (first b) sgl) (push (first b) dbl)))))
      (values (nreverse sgl) (nreverse dbl)))))

(defun %let*-float-rep (b binding-info real-body captured mutated needs-boxing
                        body dbl-decl-names sgl-decl-names)
  "The native float slot kind (:DOUBLE / :SINGLE / NIL) of the LET* binding B,
   decided with the init in its own scope, after the earlier siblings. A binding
   declared DOUBLE-FLOAT or SINGLE-FLOAT qualifies when its init is typed so; an
   undeclared one qualifies as %INFERRED-FLOAT-KIND says, a later init or the
   body being where it must be read in float arithmetic."
  (let* ((var (first b)) (init (second b)) (nm (var-name var)))
    (when (and (not (third b))
               init
               (not (member nm captured :test #'string=))
               (not (member nm needs-boxing :test #'string=)))
      (cond ((member nm dbl-decl-names :test #'string=)
             (and (double-float-typed-p init) :double))
            ((member nm sgl-decl-names :test #'string=)
             (and (single-float-typed-p init) :single))
            (t
             (%inferred-float-kind var init binding-info body mutated captured
                                   (append (mapcar #'second
                                                   (cdr (member b binding-info :test #'eq)))
                                           real-body)))))))

(defun rekey-by-binding (name-alist binding-info)
  "Re-key a (NAME . INFO) alist to (SLOT-KEY . INFO) using BINDING-INFO. Entries
   naming nothing this form binds are dropped; the declaration scanners run over
   a body's own head declarations, which name that body's own variables."
  (loop for e in name-alist
        for b = (find (car e) binding-info
                      :key (lambda (b) (var-name (first b))) :test #'string=)
        when b collect (cons (fourth b) (cdr e))))

(defun rekey-by-param (name-alist params local-keys)
  "REKEY-BY-BINDING for a function body, where the slots belong to PARAMS and
   LOCAL-KEYS maps each param symbol to its slot key."
  (loop for e in name-alist
        for p = (find (car e) params :key #'var-name :test #'string=)
        when p collect (cons (cdr (assoc p local-keys)) (cdr e))))

(defun %nonneg-double-keys (binding-info double-rep-names mutated)
  "The (:NONNEG . SLOT-KEY) entries for the native-double bindings of a parallel LET that are never assigned and are
   bound to a form that cannot be negative, so that (SQRT var) in the body is a double (%DOUBLE-NONNEG-P). A LET*
   notes the same when it installs each binding; a typed LET* reaches here as nested LETs (%LET*-NESTED-FORM)."
  (loop for b in binding-info
        for nm = (var-name (first b))
        when (and (second b) (not (third b))
                  (member nm double-rep-names :test #'string=)
                  (not (member nm mutated :test #'string=))
                  (%double-nonneg-p (second b)))
          collect (cons :nonneg (fourth b))))

(defun binding-keys-named (binding-info names)
  "The slot keys of the BINDING-INFO entries whose variable name is in NAMES.
   Bridges the name-keyed representation analyses (long-rep-names etc., which are
   computed from declarations before slots exist) to the slot-keyed native
   tables."
  (loop for b in binding-info
        when (member (var-name (first b)) names :test #'string=)
          collect (fourth b)))

(defun %special-push-instrs (pairs)
  "Push PAIRS, each (SYMBOL . VALUE-INSTRS), in binding order; 3 or more at once."
  (dolist (pair pairs) (xref-record-use :binds (car pair)))
  (labels ((one (pair)
             (append (compile-sym-lookup (car pair))
                     '((:castclass "Symbol"))
                     (cdr pair)
                     '((:call "DynamicBindings.Push"))))
           (many (items)
             (let ((n (length items)))
               (append
                (loop for (sym . value) in items
                      append (append (compile-sym-lookup sym)
                                     '((:castclass "Symbol"))
                                     value))
                `((:call ,(format nil "DynamicBindings.PushGroup~D" n))))))
           (chunk (items)
             (if (< (length items) +min-special-group+)
                 (loop for pair in items append (one pair))
                 (many items))))
    (cond ((null pairs) '())
          ((<= (length pairs) +max-special-group+)
           (chunk pairs))
          (t
           (loop for rest on pairs by (lambda (r) (nthcdr +max-special-group+ r))
                 append (chunk (subseq rest 0 (min +max-special-group+
                                                   (length rest)))))))))

(defun compile-let-with-specials (init-instrs bind-instrs body-instrs special-syms)
  "Wrap body with try/finally for special variable cleanup if needed."
  (if (null special-syms)
      (eliminate-single-ref-locals `(,@init-instrs ,@bind-instrs ,@body-instrs) body-instrs)
      (let ((result-key (gen-local "RESULT"))
            (depth-key (gen-local "BDEPTH")))
        `(,@init-instrs
          (:declare-local ,depth-key "Int32")
          ,@(if (>= (length special-syms) +min-special-group+)
                `((:ldc-i4 ,(length special-syms))
                  (:call "DynamicBindings.BindGroupDepth"))
                '((:call "DynamicBindings.BindDepth")))
          (:stloc ,depth-key)
          ,@bind-instrs
          (:declare-local ,result-key "LispObject")
          (:begin-exception-block)
          ,@body-instrs
          (:stloc ,result-key)
          (:begin-finally-block)
          (:ldloc ,depth-key)
          (:call "DynamicBindings.UnbindTo")
          (:end-exception-block)
          (:ldloc ,result-key)))))

(defun %wrap-special-pop (sym inner-instrs)
  "INNER-INSTRS inside a protected region whose cleanup pops SYM's dynamic
   binding. The region begins AFTER the DynamicBindings.Push that established
   it, so the cleanup can only run on a path where the push happened -- which is
   what makes a per-binding region safe where one shared region is not. Pop
   finds its entry by symbol, so popping a binding that was never pushed would
   take an ENCLOSING binding of the same name instead."
  (let ((result-key (gen-local "SRES")))
    `((:declare-local ,result-key "LispObject")
      (:begin-exception-block)
      ,@inner-instrs
      (:stloc ,result-key)
      (:begin-finally-block)
      ,@(compile-sym-lookup sym)
      (:castclass "Symbol")
      (:call "DynamicBindings.Pop")
      (:end-exception-block)
      (:ldloc ,result-key))))

(defun %compile-let-star-specials (segments tail-instrs body-instrs)
  "Assemble a LET* whose bindings are evaluated one at a time. SEGMENTS is
   innermost-first; each is (INSTRUCTIONS . SYMBOL), where INSTRUCTIONS ends
   with SYMBOL's DynamicBindings.Push. TAIL-INSTRS is what the last special
   binding is followed by.

   One special binding gets a region of its own that pops it. Two or more share
   one region that opens BEFORE the first of them, with the depth of the binding
   stack taken at that point, and its cleanup unbinds down to that depth: an
   init that exits non-locally -- a THROW, a RETURN-FROM, an error -- leaves
   the region having undone exactly the bindings pushed so far, however many
   that was, and a binding made before the region opened is never touched. (A
   region opened after the last push would miss the earlier bindings when a
   later init exits; that is why this once nested one region per binding, each
   paying its own cleanup call.)

   With no special bindings this is the plain instruction sequence -- the same
   one COMPILE-LET-WITH-SPECIALS produces for that case, peephole included -- so
   an ordinary LET* is unchanged."
  (cond
    ((null segments)
     (eliminate-single-ref-locals (append tail-instrs body-instrs) body-instrs))
    ((null (cdr segments))
     (let ((inner (append tail-instrs body-instrs)))
       (dolist (seg segments inner)
         (setq inner (append (car seg) (%wrap-special-pop (cdr seg) inner))))))
    (t
     (let ((result-key (gen-local "SRES"))
           (depth-key (gen-local "BDEPTH")))
       `((:declare-local ,depth-key "Int32")
         (:call "DynamicBindings.BindDepth")
         (:stloc ,depth-key)
         (:declare-local ,result-key "LispObject")
         (:begin-exception-block)
         ,@(loop for seg in (reverse segments) append (car seg))
         ,@tail-instrs
         ,@body-instrs
         (:stloc ,result-key)
         (:begin-finally-block)
         (:ldloc ,depth-key)
         (:call "DynamicBindings.UnbindTo")
         (:end-exception-block)
         (:ldloc ,result-key))))))

(defun compile-let-star (bindings body)
  "Compile let* by delegating to compile-let with sequential flag."
  (compile-let bindings body t))

;;; A parameter declared an array that the body also assigns (the swap of a source and a destination grid in
;;; a stencil: (rotatef src dst)) does not have its element buffer fetched once: the buffer was taken from the
;;; first array. An iteration form that does not itself assign the parameter can take it, so such a form is
;;; wrapped in (LET ((V V)) (DECLARE (TYPE SPEC V)) FORM): V is then a variable nothing assigns, bound to the
;;; same array, and the loop reads it like any other declared array.

(defun %array-param-rebound-p (sym body)
  "True when SYM may be bound by a binding form inside BODY: a conservative scan, so that a wrap that names
   the outer variable never lands where the name means another."
  (let ((budget 400000))
    (labels ((in-p (tree) (%tree-mentions-p tree (list sym)))
             (pair-var-p (b) (or (eq b sym) (and (consp b) (eq (car b) sym))))
             (walk (f)
               (when (and (consp f) (plusp (decf budget)))
                 (let ((op (and (symbolp (car f)) (symbol-name (car f)))))
                   (when (and op (consp (cdr f)))
                     (cond ((member op '("LET" "LET*" "SYMBOL-MACROLET" "PROG" "PROG*" "DO" "DO*") :test #'string=)
                            (when (and (listp (cadr f)) (some #'pair-var-p (cadr f)))
                              (return-from %array-param-rebound-p t)))
                           ((member op '("DOTIMES" "DOLIST" "DO-SYMBOLS") :test #'string=)
                            (when (and (consp (cadr f)) (eq (car (cadr f)) sym))
                              (return-from %array-param-rebound-p t)))
                           ((member op '("LAMBDA" "MULTIPLE-VALUE-BIND" "DESTRUCTURING-BIND" "HANDLER-CASE"
                                         "MACROLET" "WITH-SLOTS" "WITH-ACCESSORS" "WITH-OPEN-FILE"
                                         "WITH-INPUT-FROM-STRING" "WITH-OUTPUT-TO-STRING")
                                   :test #'string=)
                            (when (in-p (cadr f)) (return-from %array-param-rebound-p t)))
                           ((member op '("FLET" "LABELS") :test #'string=)
                            (when (and (listp (cadr f)) (some (lambda (d) (and (consp d) (in-p (cdr d)))) (cadr f)))
                              (return-from %array-param-rebound-p t)))
                           ((string= op "LOOP")
                            (loop for (a b) on (cdr f)
                                  when (and (symbolp a) a (member (symbol-name a) '("FOR" "AS" "WITH" "INTO") :test #'string=)
                                            (or (eq b sym) (and (consp b) (in-p b))))
                                    do (return-from %array-param-rebound-p t))))))
                 (loop for tail on f
                       do (walk (car tail))
                          (when (and (cdr tail) (atom (cdr tail))) (return))))))
      (walk body)
      nil)))

(defun %scope-assigned-array-params (body required)
  "BODY, with the iteration forms that read an array parameter the body assigns elsewhere wrapped in a LET
   that rebinds it with its declared type (see above). BODY itself when nothing qualifies."
  (let* ((decls (loop for f in body while (and (consp f) (eq (car f) 'declare)) collect f))
         (rest (nthcdr (length decls) body))
         (checks (loop for f in rest
                       while (and (consp f) (member (car f) '(%check-simple-decl %check-arg-decl %tco-checks-done)))
                       collect f))
         (rest (nthcdr (length checks) rest))
         (specs '()))
    (when (or *emit-frame-locals* (null decls))
      (return-from %scope-assigned-array-params body))
    (dolist (d decls)
      (dolist (decl (cdr d))
        (when (consp decl)
          (let* ((typed (eq (car decl) 'type))
                 (spec (if typed (cadr decl) (car decl)))
                 (vars (if typed (cddr decl) (cdr decl))))
            (when (and (not (member (car decl) '(special ignore ignorable dynamic-extent)))
                       (or (%simple-array-backing-kind spec)
                           (let ((s (%array-spec-of-type spec))) (and s (eq (third s) '*)))))
              (dolist (v vars)
                (when (and (symbolp v) v (member v required :test #'eq) (not (global-special-p v)))
                  (push (cons v spec) specs))))))))
    (when (null specs)
      (return-from %scope-assigned-array-params body))
    (let* ((names (mapcar (lambda (e) (var-name (car e))) specs))
           (mutated (find-mutated-and-captured-vars rest names))
           (captured (nth-value 1 (find-mutated-and-captured-vars rest names)))
           (cands (loop for e in specs
                        for n = (var-name (car e))
                        when (and (member n mutated :test #'string=)
                                  (not (member n captured :test #'string=))
                                  (not (%array-param-rebound-p (car e) rest)))
                          collect e)))
      (let ((changed nil)
            (expandable (and (not (%tree-binds-local-operators-p rest))
                             (loop for e in specs unless (%array-param-rebound-p (car e) rest) collect (car e)))))
        (when (and (null cands) (null expandable))
          (return-from %scope-assigned-array-params body))
        (labels ((iter-p (f)
                   (and (consp f) (symbolp (car f)) (car f)
                        (member (symbol-name (car f)) '("LOOP" "DOTIMES" "DO" "DO*" "DOLIST") :test #'string=)))
                 (rw (f)
                   (cond ((atom f) f)
                         ((eq (car f) 'quote) f)
                         ;; a call of a macro that mentions the array and expands into an iteration: the
                         ;; iteration is what the buffer fetch looks for, so the expansion takes its place
                         ((and expandable (not (iter-p f)) (symbolp (car f)) (car f)
                               (%tree-mentions-p f expandable)
                               (let ((e (%expand-local-macro-operand f)))
                                 (and (not (eq e f)) (consp e) (%tree-has-iteration-p e))))
                          (setq changed t)
                          (rw (%expand-local-macro-operand f)))
                         ((iter-p f)
                          (let* ((assigned (find-mutated-and-captured-vars (list f) (mapcar (lambda (e) (var-name (car e))) cands)))
                                 (vs (loop for e in cands
                                           when (and (not (member (var-name (car e)) assigned :test #'string=))
                                                     (%tree-mentions-p f (list (car e))))
                                             collect e)))
                            (cond (vs (setq changed t)
                                      `(let ,(mapcar (lambda (e) (list (car e) (car e))) vs)
                                         (declare ,@(mapcar (lambda (e) `(type ,(cdr e) ,(car e))) vs))
                                         ,f))
                                  (t (rw-list f)))))
                         (t (rw-list f))))
                 (rw-list (f)
                   (let ((out '()) (tail f))
                     (loop while (consp tail) do (push (rw (car tail)) out) (setq tail (cdr tail)))
                     (let ((r (nreverse out))) (when tail (setf (cdr (last r)) tail)) r))))
          (let ((new (mapcar #'rw rest)))
            (if changed
                `(,@decls ,@checks ,@new)
                body)))))))

(defun %tree-binds-local-operators-p (tree)
  "True when TREE holds a form that defines a local function, macro or symbol macro (FLET, LABELS, MACROLET,
   SYMBOL-MACROLET): a call inside it may name that definition, which a scan before the body is compiled
   cannot tell from a global macro."
  (let ((budget 400000))
    (labels ((walk (f)
               (when (and (consp f) (plusp (decf budget)))
                 (when (and (symbolp (car f)) (car f)
                            (member (symbol-name (car f)) '("FLET" "LABELS" "MACROLET" "SYMBOL-MACROLET")
                                    :test #'string=))
                   (return-from %tree-binds-local-operators-p t))
                 (loop for tail on f
                       do (walk (car tail))
                          (when (and (cdr tail) (atom (cdr tail))) (return))))))
      (walk tree)
      nil)))

(defun %tree-has-iteration-p (tree)
  "True when TREE holds a LOOP, DOTIMES, DO, DO* or DOLIST form."
  (let ((budget 400000))
    (labels ((walk (f)
               (when (and (consp f) (plusp (decf budget)))
                 (when (and (symbolp (car f)) (car f)
                            (member (symbol-name (car f)) '("LOOP" "DOTIMES" "DO" "DO*" "DOLIST") :test #'string=))
                   (return-from %tree-has-iteration-p t))
                 (unless (eq (car f) 'quote)
                   (loop for tail on f
                         do (walk (car tail))
                            (when (and (cdr tail) (atom (cdr tail))) (return)))))))
      (walk tree)
      nil)))

(defun let-substitute-pure-multi-reads (bindings body)
  "For the typed-operand fold only: the LET of BINDINGS and BODY as its body with each init in place of
   every read of its variable, or NIL. Taken when some variable is read more than once (the single-read
   case is LET-SUBSTITUTE-SINGLE-READS) and nothing can tell the difference: every init is a variable, a
   constant or integer arithmetic on them (%LET-SUBST-MOVABLE-P), the body is one form made only of calls
   to +LET-SUBST-OPS+ (no inner binder to capture an init's variable, nothing that sets a variable), and
   the copies stay small. Babel's UB-GET of two or four octets, (let ((v vec) (i idx)) ... (aref v (+ i 0))
   ... (aref v (+ i 1)) ...), is this shape."
  (when (and (not *emit-source-lines*)
             (consp bindings)
             (<= (length bindings) 4)
             (every (lambda (b) (and (consp b) (symbolp (car b)) (car b)
                                     (not (constant-binding-name-p (car b)))
                                     (consp (cdr b)) (null (cddr b))))
                    bindings))
    (let* ((vars (mapcar #'car bindings))
           (inits (mapcar #'cadr bindings))
           (decls (loop for f in body while (and (consp f) (eq (car f) 'declare)) collect f))
           (forms (nthcdr (length decls) body)))
      (when (and (consp forms) (null (cdr forms))
                 (= (length (remove-duplicates vars)) (length vars))
                 (notany #'special-var-p vars)
                 (notany (lambda (v) (nth-value 1 (lookup-symbol-macro v))) vars)
                 (every (lambda (d)
                          (every (lambda (spec)
                                   (and (consp spec) (member (car spec) '(ignore ignorable))
                                        (every (lambda (n) (member n vars)) (cdr spec))))
                                 (cdr d)))
                        decls)
                 (every #'%let-subst-movable-p inits)
                 (%let-subst-size (car forms) 400)
                 (not (%let-subst-hidden-reads-p (car forms))))
        (let* ((form (car forms))
               (counts (mapcar (lambda (v) (%count-symbol v form 400)) vars)))
          (when (and (notany #'null counts)
                     (some (lambda (n) (> n 1)) counts)
                     (every (lambda (n) (<= n 8)) counts)
                     ;; the copies: reads times the init's size, in all
                     (<= (loop for n in counts for init in inits
                               sum (* n (or (%let-subst-size init 100) 100)))
                         160)
                     (notany (lambda (e) (eq e :opaque)) (%let-subst-spine form vars))
                     (%let-subst-reachable-p form vars))
            (labels ((tail-var (x)
                       (loop (cond ((and (consp x) (eq (car x) 'the) (consp (cdr x)) (consp (cddr x)))
                                    (setf x (caddr x)))
                                   (t (return x)))))
                     (subst-form (x)
                       (cond ((symbolp x)
                              (let ((i (position x vars)))
                                (if i
                                    (let ((init (nth i inits)))
                                      (if (and (consp init) (eq x (tail-var form)))
                                          (list 'values init)
                                          init))
                                    x)))
                             ((atom x) x)
                             ((eq (car x) 'quote) x)
                             (t (let ((a (subst-form (car x)))
                                      (d (subst-form (cdr x))))
                                  (if (and (eq a (car x)) (eq d (cdr x))) x (cons a d)))))))
              (subst-form form))))))))
