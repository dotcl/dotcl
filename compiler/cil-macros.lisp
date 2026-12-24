;;; cil-macros.lisp: Standard macro definitions
;;; Part of the CIL compiler (A2 instruction list architecture)

(in-package :dotcl.cil-compiler)

;;; ============================================================
;;; Standard macros (installed at compile-time load)
;;; ============================================================

;;; --- destructuring-bind ---

(defun %normalize-db-pattern (pattern)
  "Normalize dotted tails to &rest: (a b . c) -> (a b &rest c)"
  (cond
    ((null pattern) nil)
    ((atom pattern) (list '&rest pattern))
    (t (cons (car pattern) (%normalize-db-pattern (cdr pattern))))))

(defun %db-arg-counts (pattern)
  "Return (values NREQ MAX) for a normalized destructuring PATTERN (no &WHOLE):
   the number of required elements, and the largest number of elements it
   accepts, or NIL when &REST, &BODY or &KEY lets it take any number."
  (let ((nreq 0) (nopt 0) (mode :required))
    (dolist (elem pattern)
      (cond ((eq elem '&optional) (setq mode :optional))
            ((member elem '(&rest &body &key))
             (return-from %db-arg-counts (values nreq nil)))
            ((eq elem '&aux) (return))
            ((member elem '(&allow-other-keys &whole &environment)) nil)
            ((eq mode :required) (incf nreq))
            (t (incf nopt))))
    (values nreq (+ nreq nopt))))

(defun %db-bindings (pattern form-var &optional (strict t))
  "Generate let* bindings for destructuring PATTERN against FORM-VAR.

   STRICT (the default) checks the shape of the list the way CLHS 3.4.4 and
   3.4.5 ask of a macro or destructuring lambda list: a missing required
   element, elements left over when there is no &REST, &BODY or &KEY to take
   them, and a malformed tail for &KEY each signal a PROGRAM-ERROR.

   STRICT NIL drops all of these checks, for the one caller whose lambda list is
   specified not to be a real one: the :ARGUMENTS option of
   DEFINE-METHOD-COMBINATION, which is matched against whatever arguments the
   generic function was called with and binds a default wherever they do not
   reach. There a missing required argument is NIL, and a trailing (2 3) is an
   ordinary &REST tail that &KEY simply finds nothing in, not a malformed
   argument list."
  (let ((bindings nil)
        (rest-var form-var)
        (mode :required)
        (nreq 0)
        (max nil)
        (tail-checked (not strict))
        (key-tail nil)
        (key-keywords nil)
        (key-shape-cell nil)
        (allow-other-keys-p nil))
    ;; Handle &whole
    (when (and (consp pattern) (eq (car pattern) '&whole))
      (let ((whole-var (cadr pattern)))
        (if (symbolp whole-var)
            (push (list whole-var form-var) bindings)
            ;; &whole (a . b): recursively destructure the pattern
            (dolist (b (%db-bindings whole-var form-var strict))
              (push b bindings))))
      (setq pattern (cddr pattern)))
    ;; Normalize dotted pairs
    (setq pattern (%normalize-db-pattern pattern))
    (multiple-value-setq (nreq max) (%db-arg-counts pattern))
    (when (and strict (null max))
      (setq tail-checked t))
    (flet ((check-tail ()
             ;; Nothing may be left once the required and optional elements
             ;; have been taken, when nothing else takes the rest.
             (unless tail-checked
               (setq tail-checked t)
               (push (list (gensym "TAILCHK")
                           `(if ,rest-var (%db-too-many ,form-var ,nreq ,max) nil))
                     bindings)))
           (take (rest-var)
             ;; The form that takes the next required element off REST-VAR.
             (if strict
                 `(if (consp ,rest-var)
                      (car ,rest-var)
                      (%db-too-few ,form-var ,nreq ,max))
                 `(car ,rest-var))))
    ;; Process elements
    (dolist (elem pattern)
      (cond
        ((eq elem '&optional) (setq mode :optional))
        ((or (eq elem '&rest) (eq elem '&body)) (setq mode :rest))
        ((eq elem '&key)
         (setq mode :key
               key-tail rest-var)
         ;; Check the shape of what &KEY is about to consume once, here, before
         ;; any key is looked up: the per-key MEMBER below cannot tell a missing
         ;; key from a list whose pairs are out of step. An unknown key is reported in the
         ;; same check, before any default form runs. Filled in below.
         (when strict
           (setq key-shape-cell (list (gensym "KEYCHK") nil))
           (push key-shape-cell bindings)))
        ((eq elem '&allow-other-keys) (setq allow-other-keys-p t))
        ((eq elem '&aux) (check-tail) (setq mode :aux))
        (t
         (case mode
           (:required
            (let ((new-rest (gensym "REST")))
              (if (consp elem)
                  ;; Nested destructuring
                  (let ((sub-var (gensym "SUB")))
                    (push (list sub-var (take rest-var)) bindings)
                    (dolist (b (%db-bindings elem sub-var strict))
                      (push b bindings))
                    (push (list new-rest `(cdr ,rest-var)) bindings))
                  (if (null elem)
                      ;; NIL means empty-list sub-pattern: value must be NIL
                      (let ((check-var (gensym "NILCHK")))
                        (push (list check-var (take rest-var)) bindings)
                        (push (list (gensym "IGNORE")
                                    `(if ,check-var (error 'program-error) nil)) bindings)
                        (push (list new-rest `(cdr ,rest-var)) bindings))
                      (progn
                        (push (list elem (take rest-var)) bindings)
                        (push (list new-rest `(cdr ,rest-var)) bindings))))
              (setq rest-var new-rest)))
           (:optional
            (let* ((var-spec (if (consp elem) (car elem) elem))
                   (default (if (consp elem) (cadr elem) nil))
                   (supplied-p (if (consp elem) (caddr elem) nil))
                   (new-rest (gensym "REST")))
              (if (consp var-spec)
                  ;; Nested destructuring in optional position: ((y z) default)
                  (let ((sub-var (gensym "OSUB")))
                    (push (list sub-var `(if ,rest-var (car ,rest-var) ,default)) bindings)
                    (dolist (b (%db-bindings var-spec sub-var strict))
                      (push b bindings))
                    (when supplied-p
                      (push (list supplied-p `(if ,rest-var t nil)) bindings)))
                  (progn
                    (push (list var-spec `(if ,rest-var (car ,rest-var) ,default)) bindings)
                    (when supplied-p
                      (push (list supplied-p `(if ,rest-var t nil)) bindings))))
              (push (list new-rest `(if ,rest-var (cdr ,rest-var) nil)) bindings)
              (setq rest-var new-rest)))
           (:rest
            (if (consp elem)
                ;; Nested destructuring on &rest/&body
                (let ((sub-var (gensym "RSUB")))
                  (push (list sub-var rest-var) bindings)
                  (dolist (b (%db-bindings elem sub-var strict))
                    (push b bindings)))
                (push (list elem rest-var) bindings)))
           (:key
            (let* ((key-spec (if (consp elem) elem (list elem)))
                   (var-spec (car key-spec))
                   ;; var-spec can be: symbol, (keyword var), or (keyword (destructure-pattern))
                   (inner-var (if (consp var-spec) (cadr var-spec) var-spec))
                   (keyword (if (consp var-spec)
                                (car var-spec)
                                (intern (symbol-name var-spec) "KEYWORD")))
                   (default (cadr key-spec))
                   (supplied-p (caddr key-spec))
                   (found-var (gensym "KV")))
              (push keyword key-keywords)
              (push (list found-var `(%db-key-tail ',keyword ,rest-var)) bindings)
              (if (consp inner-var)
                  ;; Nested destructuring in key position: ((:A (B C)) default)
                  (let ((sub-var (gensym "KSUB")))
                    (push (list sub-var `(if ,found-var (cadr ,found-var) ,default)) bindings)
                    (dolist (b (%db-bindings inner-var sub-var strict))
                      (push b bindings))
                    (when supplied-p
                      (push (list supplied-p `(if ,found-var t nil)) bindings)))
                  (progn
                    (push (list inner-var `(if ,found-var (cadr ,found-var) ,default)) bindings)
                    (when supplied-p
                      (push (list supplied-p `(if ,found-var t nil)) bindings))))))
           (:aux
            ;; &aux (var init-form): simple sequential binding
            (let* ((var (if (consp elem) (car elem) elem))
                   (init (if (consp elem) (cadr elem) nil)))
              (push (list var init) bindings)))))))
    (when key-shape-cell
      (setf (cadr key-shape-cell)
            `(%db-key-check ,key-tail ',(reverse key-keywords) ,allow-other-keys-p)))
    (check-tail))
    (nreverse bindings)))

(defun %db-has-nil-var (pattern)
  "Check if a destructuring-bind pattern contains NIL as a variable name in required position."
  (when (consp pattern)
    (do ((rest pattern (cdr rest)))
        ((not (consp rest)) nil)
      (let ((elem (car rest)))
        (cond
          ((member elem '(&optional &rest &body &key &allow-other-keys &aux &whole))
           (return nil))  ; stop checking after lambda-list keywords
          ((null elem)
           (return t))
          ((consp elem)
           (when (%db-has-nil-var elem)
             (return t))))))))

;;; The syntax of a destructuring lambda list (CLHS 3.4.5), as DESTRUCTURING-BIND takes it:
;;; [&whole var] required* [&optional ...] [{&rest | &body} var] [&key ...] [&allow-other-keys]
;;; [&aux ...], where a required variable, a &rest variable, and a variable of a &optional /
;;; &key entry may itself be a destructuring lambda list.  The dotted tail (a . b) means &rest.
(defun %check-destructuring-pattern (pattern &optional (who 'destructuring-bind))
  (labels ((bad (control &rest args)
             (error 'program-error :format-control "~S: ~?" :format-arguments (list who control args)))
           (var-p (v) (and v (symbolp v) (not (keywordp v))
                           (char/= (char (symbol-name v) 0) #\&)))
           (lk-p (x) (and x (symbolp x) (char= (char (symbol-name x) 0) #\&)))
           (var-or-pattern (v ll)
             ;; NIL stands for the empty list: a pattern that matches nothing
             (cond ((var-p v)) ((null v))
                   ((consp v) (check v nil))
                   (t (bad "~S is not a variable in ~S" v ll))))
           (entry (x ll max keyp)
             ;; VAR | (VAR [INIT [SVAR]]); for &key also ((KEYWORD VAR) [INIT [SVAR]])
             (cond ((var-p x))
                   ((and (consp x) (null (cdr (last x))) (<= (length x) max))
                    (let ((v (car x)))
                      (cond ((and keyp (consp v))
                             (unless (and (consp (cdr v)) (null (cddr v)) (symbolp (car v)))
                               (bad "malformed entry ~S in ~S" x ll))
                             (var-or-pattern (cadr v) ll))
                            (t (var-or-pattern v ll)))))
                   (t (bad "malformed entry ~S in ~S" x ll))))
           (check (ll top)
             (let ((rest ll) (state :required) (stage 0))
               (loop
                 (cond
                   ((null rest) (return))
                   ((atom rest)
                    (unless (and (var-p rest) (member state '(:required :optional))) (bad "malformed tail in ~S" ll))
                    (return)))
                 (let ((x (car rest)))
                   (cond
                     ((lk-p x)
                      (case x
                        (&whole
                         (unless (and (eq rest ll) (consp (cdr rest))) (bad "&WHOLE is out of place in ~S" ll))
                         (var-or-pattern (cadr rest) ll)
                         (setf rest (cdr rest)))
                        ((&optional &rest &body &key &allow-other-keys &aux)
                         (let ((n (case x (&optional 1) ((&rest &body) 2) (&key 3) (&allow-other-keys 4) (t 5))))
                           (when (or (< n stage) (and (= n stage) (/= n 4)) (and (= n 4) (< stage 3)))
                             (bad "~S is out of place in ~S" x ll))
                           (setf stage n)
                           (setf state (case x (&optional :optional) ((&rest &body) :rest-done) (&key :key)
                                         (&allow-other-keys :aok) (t :aux)))
                           (when (member x '(&rest &body))
                             (unless (consp (cdr rest)) (bad "~S needs a variable in ~S" x ll))
                             (var-or-pattern (cadr rest) ll)
                             (setf rest (cdr rest)))))
                        (t (bad "~S is not allowed in ~S" x ll))))
                     (t
                      (case state
                        (:required (var-or-pattern x ll))
                        (:optional (entry x ll 3 nil))
                        (:key (entry x ll 3 t))
                        (:aux (entry x ll 2 nil))
                        (t (bad "unexpected ~S in ~S" x ll))))))
                 (setf rest (cdr rest))))))
    (cond ((null pattern))
          ((consp pattern) (check pattern t))
          (t (bad "~S is not a destructuring lambda list" pattern)))))

(setf (gethash 'destructuring-bind *macros*)
      (lambda (form)
        ;; (destructuring-bind pattern expr body...)
        (%check-destructuring-pattern (cadr form))
        (let ((pattern (cadr form))
              (expr (caddr form))
              (body (cdddr form))
              (temp (gensym "FORM")))
          `(let* ((,temp ,expr)
                  ,@(%db-bindings pattern temp))
             ,@body))))

;;; --- loop ---
;;; LOOP implementation moved to compiler/loop.lisp (CMUCL-derived)
;;; Old hand-written implementation removed.

;;; --- setf expander table ---
(defvar *setf-expanders* (make-hash-table :test #'equal :synchronized t)
  "Table of custom setf expanders: accessor-name-string -> (lambda (place value) expanded-form)")

(defvar *setf-expander-store-counts* (make-hash-table :test #'equal :synchronized t)
  "Number of store variables a defsetf-registered expander expects (keyed like
   *setf-expanders*). Absent => 1. A defsetf long form may declare several store
   variables (e.g. (defsetf gp (o) (nx ny) ...)); GET-SETF-EXPANSION must then
   return that many store variables, so the count is recorded here at defsetf
   time and consulted in %get-setf-expansion.")

;;; --- struct info table for :include support ---
(defvar *struct-accessor-types* (make-hash-table :test (function eq) :synchronized t)
  "Accessor symbol -> the slot's declared :TYPE, for the accessors registered in
*STRUCT-ACCESSORS*. FIXNUM-TYPED-P reads it: a slot declared to hold an integer
that fits an int64 answers as a fixnum, which is what puts the READ of such a
slot on the raw path. Without it the store could be raw while every read boxed
the value back up -- worse than boxing once, because the box was at least shared
before.")

(defvar *struct-info* (make-hash-table :test #'eq :synchronized t)
  "Table of struct metadata: symbol -> plist (:slots :parent :conc-prefix)")

;;; Which slots of a structure are stored raw.
;;;
;;; A slot qualifies when its declared type is an integer type that fits an
;;; int64: FIXNUM, (SIGNED-BYTE N<=64), (UNSIGNED-BYTE N<64), (INTEGER LO HI)
;;; within range. Nothing wider, because the storage is a long and a value that
;;; does not fit would have to become a bignum somewhere.
;;;
;;; Returns a list with one entry per slot: the position in the raw array, or
;;; -1 for a slot that stays boxed. NIL when no slot qualifies, which is the
;;; signal not to emit a registration at all.
(defun %deftype-slot-storage-type (declared)
  "DECLARED with a DEFTYPE expanded, when what it expands to is an integer range within
   32 bits (an index type such as (unsigned-byte 31)): such a slot is stored raw, as the
   same range written out is. A wider range behind a DEFTYPE name (a 64-bit class one)
   stays as declared, boxed: its values are small in practice, and the raw form of a
   small node costs more than the cached boxed fixnum."
  (let* ((expanded (%typexpand-for-range declared))
         (r (and (not (eq expanded declared)) (integer-type-range expanded))))
    (if (and r (>= (car r) (- (ash 1 31))) (< (cdr r) (ash 1 32)))
        expanded
        declared)))

(defun %normalize-slot-integer-type (ty)
  "A slot type written as an AND of integer types with FIXNUM ((and fixnum (integer 0 *)), (and fixnum
   unsigned-byte)) or as (MOD n), as the (INTEGER lo hi) it is: INTEGER-TYPE-RANGE, which decides which
   slots are stored raw, reads only the plain forms, so an index slot written that way was boxed and
   every INCF of it allocated. FIXNUM is the whole int64 range here. Any other type is returned as it is."
  (cond ((and (consp ty) (eq (car ty) 'mod) (integerp (cadr ty)) (plusp (cadr ty)))
         (list 'integer 0 (1- (cadr ty))))
        ((and (consp ty) (eq (car ty) 'and) (cdr ty)
              (every (lambda (c) (or (member c '(fixnum unsigned-byte integer))
                                     (and (consp c) (member (car c) '(integer signed-byte unsigned-byte mod)))))
                     (cdr ty)))
         (let ((r (declared-integer-range ty)))
           (if (and r (range-fits-int64-p r))
               (list 'integer (car r) (cdr r))
               ty)))
        (t ty)))

(defun %slot-raw-kind (slot)
  "0 when SLOT is stored as a raw int64, 1 when as a raw double, 2 when as a
   raw single-float (its bits in the low half of the long), 3 when as the bits
   of an (unsigned-byte 64), NIL when it stays boxed."
  (let ((ty (let ((declared (getf (cddr slot) :type)))
              ;; A DEFTYPE that names an integer range decides the storage as its
              ;; expansion does (fixed here, when the structure is defined).
              (if (and declared (not (member declared '(fixnum double-float long-float
                                                         single-float short-float))))
                  (%deftype-slot-storage-type declared)
                  declared))))
    (cond ((null ty) nil)
          ((member ty (quote (double-float long-float))) 1)
          ((member ty (quote (single-float short-float))) 2)
          ((%u64-value-type-p ty) 3)
          (t (let ((r (if (eq ty (quote fixnum))
                          (cons +int64-min+ +int64-max+)
                          (integer-type-range ty))))
               (and r (range-fits-int64-p r) 0))))))

(defun %slot-raw-p (slot)
  "T when SLOT is stored raw at all (either kind)."
  (and (%slot-raw-kind slot) t))

(defun %struct-full-layout (slots)
  "One (POSITION . KIND) per slot: the position in the raw array, or -1 with
   kind 0 for a slot that stays boxed."
  (let ((pos -1))
    (mapcar (lambda (s)
              (let ((k (%slot-raw-kind s)))
                (if k
                    (progn (incf pos) (cons pos k))
                    (cons -1 0))))
            slots)))

(defun %struct-raw-layout (slots)
  (let ((map (%struct-full-layout slots)))
    (and (some (lambda (e) (>= (car e) 0)) map) map)))

;;; Layout versions.
;;;
;;; A compiled call site does not name the slot it reads: DEFSTRUCT resolves the
;;; accessor to a position and the caller emits that integer. Redefining the
;;; structure with the slots in a different order therefore makes every caller
;;; compiled against the old definition read a DIFFERENT slot, and read it
;;; silently -- it is a valid index into a valid instance. Changing only a
;;; slot's type is caught today (the raw kind no longer matches and the value
;;; fails a cast) but reports as a cast error, which says nothing about what
;;; actually happened.
;;;
;;; So each structure name carries a version that changes exactly when its slot
;;; layout does, and the version travels WITH the index: the emitted constant is
;;; (VERSION << 16) | INDEX. Version 0 packs to the index itself, so a structure
;;; that was never redefined emits byte-identical code -- the check costs the
;;; existing programs nothing, not even an instruction.
;;;
;;; The version is a counter rather than a hash of the layout. A hash would be
;;; stable across images (the same layout always gets the same number), but two
;;; different layouts that collide would go back to reading the wrong slot in
;;; silence, which is the bug being fixed. A counter can disagree across images
;;; -- a FASL compiled where the structure was redefined carries a version the
;;; loading image never saw -- and that direction reports an error rather than
;;; misreading.
(defvar *struct-layout-versions* (make-hash-table :test (function eq) :synchronized t)
  "Structure name -> (VERSION . SIGNATURE) as of the last DEFSTRUCT expansion.")

(defconstant +slot-version-shift+ 16
  "Bits reserved for the slot index in a packed (VERSION << SHIFT) | INDEX.")

(defun %struct-layout-signature (slots)
  "What a slot index means: the slot names, in order, with their declared types.
   Two definitions with the same signature address the same storage, so code
   compiled against either one is interchangeable."
  (mapcar (lambda (s) (cons (car s) (getf (cddr s) :type))) slots))

(defun %struct-layout-version (name signature)
  "The layout version for NAME, bumped when SIGNATURE differs from the one the
   previous DEFSTRUCT of NAME had. Re-evaluating the same DEFSTRUCT -- what a
   REPL does on every file reload -- leaves it alone, so nothing already
   compiled goes stale."
  (let ((prev (gethash name *struct-layout-versions*)))
    (cond ((and prev (equal (cdr prev) signature)) (car prev))
          (t (let ((v (if prev (1+ (car prev)) 0)))
               (setf (gethash name *struct-layout-versions*) (cons v signature))
               v)))))

(defun %pack-slot-index (index version)
  "The constant a call site emits for slot INDEX of a structure at VERSION."
  (logior index (ash version +slot-version-shift+)))

;;; A slot store wrapped in its declared type check, when the slot has one.
;;; A NIL type -- an untyped slot -- passes the value through untouched, so a
;;; DEFSTRUCT that never used :TYPE expands to exactly what it expanded to
;;; before.
(defun %slot-check-stmt (value slot struct-name)
  "The check for one slot as a STATEMENT, or NIL when the slot has no :TYPE.

VALUE must be a form that is free to evaluate twice -- a variable or a constant
-- because the check reads it and the store reads it again. It is deliberately
not an expression wrapping the value: wrapping changed what the store SEES, and
FIXNUM-TYPED-P stopped recognizing a fixnum store through the wrapper, which
quietly took every typed slot back off the raw path."
  (let ((ty (getf (cddr slot) :type)))
    (when ty
      `(%check-slot-type ,value (quote ,ty) (quote ,struct-name)
                         (quote ,(car slot))))))

(defun %with-slot-checks (checks body)
  "BODY preceded by the non-NIL CHECKS, or BODY alone when there are none."
  (let ((cs (remove nil checks)))
    (if cs `(progn ,@cs ,body) body)))

(defun %register-struct-info (name parent conc-prefix base-offset slots
                              &optional accessors)
  "Re-register struct info at load time (called from eval-when in defstruct expansion)."
  (setf (gethash name *struct-info*)
        (list :slots slots
              :parent parent
              :accessors accessors
              :conc-prefix conc-prefix
              :type-option nil
              :named-p nil
              :initial-offset 0
              :base-offset base-offset
              :ctor-layout nil)))

(defun %make-structure-instance (name initargs)
  "MAKE-INSTANCE of the structure class NAME. Each slot takes the keyword of
   its name as initarg, as in SBCL; a slot given none gets its DEFSTRUCT
   default, evaluated as the keyword constructor would. INITARGS is the plist
   MAKE-INSTANCE received, already checked to be of even length."
  (let* ((info (or (gethash name *struct-info*)
                   (error "MAKE-INSTANCE: ~S has no structure definition" name)))
         (slots (getf info :slots))
         (keys (mapcar (lambda (s) (intern (symbol-name (car s)) "KEYWORD")) slots)))
    (unless (getf initargs :allow-other-keys)
      (loop for k in initargs by #'cddr
            unless (or (eq k :allow-other-keys) (member k keys))
              do (error "Invalid initarg ~S for class ~S" k name)))
    (apply #'%make-struct name
           (mapcar (lambda (s key)
                     (let ((tail (loop for tl on initargs by #'cddr
                                       when (eq (car tl) key) return tl)))
                       (if tail (cadr tail) (eval (cadr s)))))
                   slots keys))))

(defun %structure-instance-plan (name)
  "Keyword initarg names and compiled default thunks for structure NAME."
  (let* ((info (or (gethash name *struct-info*)
                   (error "MAKE-INSTANCE: ~S has no structure definition" name)))
         (slots (getf info :slots))
         (keys (make-array (length slots)))
         (defaults (make-array (length slots))))
    (loop for s in slots
          for i from 0
          do (setf (aref keys i) (intern (symbol-name (car s)) "KEYWORD"))
             (let ((form (cadr s)))
               (setf (aref defaults i)
                     (and form (eval `(lambda () ,form))))))
    (list keys defaults)))

;;; --- Cross-compile (make-host-2) SBCL classoid registration -------------
;;; When dotcl is used as the cross-compile host to build SBCL, SBCL's own
;;; bootstrap structs (TYPE-CLASS, META-INFO, VOP-PARSE, ...) must be
;;; registered in SBCL's classoid table via SB-KERNEL::%DEFSTRUCT: that is the
;;; table genesis reads to obtain each structure classoid's layout.  dotcl
;;; compiles DEFSTRUCT natively and never calls %DEFSTRUCT, so those classoids
;;; end up layout-less (the make-host-2 harness worked around it by hand-building
;;; DDs).  The DEFSTRUCT expander below additionally emits: ONLY when
;;; SB-XC:DEFSTRUCT is loaded (i.e. we are cross-compiling SBCL): a load-time
;;; call to %XC-DEFSTRUCT-REGISTER on the original source form, so the SBCL
;;; classoid gets registered alongside the native struct.  In ordinary dotcl
;;; use SB-XC:DEFSTRUCT is absent, so nothing is emitted and this is dead code.
(defvar *xc-pending-defstructs* nil
  "Source forms of DEFSTRUCTs seen before SB-KERNEL::%DEFSTRUCT became fbound,
   deferred until it is (early-bootstrap structs load before defstruct.lisp).")

(defun %xc-eval-defstruct (ds source-form)
  "Expand (SB-XC:DEFSTRUCT . SOURCE-FORM) and evaluate its :host expansion,
   which calls %DEFSTRUCT / %COMPILER-DEFSTRUCT to register the SBCL classoid.
   Any WARNING signalled by the registration is muffled.  Registration is a
   side channel that exists only for genesis, but it runs inside whatever file
   happens to be compiling when the deferred queue flushes; so a stray
   WARNING would set that unrelated file's COMPILE-FILE FAILURE-P.  A
   redefinition warning here is also inert: %DEFSTRUCT signals it and then
   errors out, so the pre-existing classoid is kept either way."
  (handler-bind ((warning (lambda (c)
                            (let ((r (find-restart 'muffle-warning c)))
                              (when r (invoke-restart r))))))
    (handler-case
        (eval (funcall (macro-function ds) (cons ds source-form) nil))
      (error (e)
        (format *error-output* ";; %xc-defstruct-register ~S: ~A~%"
                (if (consp (car source-form)) (caar source-form) (car source-form)) e)))))

(defun %xc-flush-pending-defstructs (ds)
  (when *xc-pending-defstructs*
    (let ((pending (nreverse *xc-pending-defstructs*)))
      (setf *xc-pending-defstructs* nil)
      (dolist (f pending) (%xc-eval-defstruct ds f)))))

(defun %xc-defstruct-register (source-form)
  "Register an SBCL classoid for SOURCE-FORM (= (name-and-options . slots)).
   Deferred until SB-KERNEL::%DEFSTRUCT is fbound; deferred entries flush on the
   next call once it is.  No-op unless SB-XC:DEFSTRUCT is loaded."
  (let ((ds (and (find-package "SB-XC") (find-symbol "DEFSTRUCT" "SB-XC"))))
    (when (and ds (macro-function ds))
      (let ((pd (and (find-package "SB-KERNEL") (find-symbol "%DEFSTRUCT" "SB-KERNEL"))))
        (if (and pd (fboundp pd))
            (progn
              (%xc-flush-pending-defstructs ds)
              (%xc-eval-defstruct ds source-form))
            (push source-form *xc-pending-defstructs*))))))

(defvar *struct-accessors* (make-hash-table :test #'eq :synchronized t)
  "Maps accessor symbol to slot index (integer) for compile-time inlining.
   Only populated for standard (non-typed) structs.")

(defvar *struct-accessor-owners* (make-hash-table :test #'eq :synchronized t)
  "Maps a standard structure's accessor symbol to the structure name its
   object is checked against.")

(defvar *struct-raw-layouts* (make-hash-table :test #'eq :synchronized t)
  "Structure name -> (VERSION . LAYOUT) for the structures that have raw slot
   storage, where LAYOUT is one (RAW-POSITION . KIND) per slot in slot order
   as %STRUCT-FULL-LAYOUT answers it: position -1 for a slot that stays boxed,
   KIND 0 for an integer slot and 1 for a double one.

   The raw POSITION is not the slot index. Only raw slots take a position, so a
   structure whose second slot is boxed has its third slot at raw position 1.
   Translating one into the other is what the per-access layout read does, and
   it costs a load, a null test and a bounds test every time -- which a call
   site holding the position already does not pay. See STRUCT-BACKING-ENTRY.

   Keyed by structure name rather than by accessor because the write path never
   sees an accessor: SETF of one expands to %STRUCT-SET, which carries only the
   object, the packed index and the value. A slot index plus this table answers
   both paths.

   REMHASHed when a redefinition leaves the structure with no raw storage, so
   the table never outlives the definition it describes. The VERSION is what a
   consumer checks before trusting a position, and it is the whole of the
   soundness argument.")

;;; The compiler's view of a standard structure's accessors: the slot index a
;;; call site emits for each one, the slot's declared type, and the SETF
;;; expansion of a store. DEFSTRUCT records it while it is macroexpanded; the
;;; fasl carries a PROCLAIM of the same data (%STRUCT-ACCESSORS-PROCLAMATION)
;;; so that code compiled in an image that only LOADed the fasl inlines the
;;; accessors too.

(defun %form-may-assign-var-p (form var)
  "True when FORM mentions the variable VAR and also contains an assignment operator: a conservative
   test, by the shape of the form, for a value form that may change VAR before the store."
  (let ((mentions nil) (assigns nil))
    (labels ((walk (x)
               (cond ((eq x var) (setq mentions t))
                     ((and (consp x) (not (eq (car x) (quote quote))))
                      (when (member (car x) '(setq setf psetq psetf incf decf push pop pushnew shiftf rotatef
                                              multiple-value-setq remf))
                        (setq assigns t))
                      (loop for rest = x then (cdr rest)
                            while (consp rest)
                            do (walk (car rest))
                            finally (when rest (walk rest)))))))
      (walk form))
    (and mentions assigns)))

(defun %standard-struct-setf-expander (raw-index slot sname)
  "The SETF expander of the accessor of SLOT (a parsed DEFSTRUCT slot) of the
   standard structure SNAME, whose call sites address the slot as RAW-INDEX.
   The slot's declared type is checked at the store, where the writer's own
   SAFETY applies -- the check compiles away entirely under (safety 0).
   %STRUCT-SET already answers the value it stored, so a value that is a
   variable or a constant needs no temporary -- and the temporary is what
   forced the value into a LispObject local, which is where a fixnum store got
   its box. Anything else keeps the LET: it has to be evaluated exactly once."
  (lambda (place value)
    (if (or (symbolp value) (constantp value))
        (%with-slot-checks
         (list (%slot-check-stmt value slot sname))
         `(%struct-set ,(cadr place) ,raw-index ,value ',sname))
        (let* ((tmp (gensym "V"))
               ;; The structure form is a subform of the place: it is evaluated
               ;; before the new value (CLHS 5.1.1.1). A variable has no effects to
               ;; order, and keeps its declared type at the store, unless the value
               ;; form assigns it (then its current value is taken first).
               (obj-form (cadr place))
               (obj (if (or (and (symbolp obj-form) (not (%form-may-assign-var-p value obj-form)))
                       (constantp obj-form))
                   obj-form (gensym "O"))))
          `(let* (,@(unless (eq obj obj-form) `((,obj ,obj-form)))
                  (,tmp ,value))
             ;; A raw slot holds an int64, so the temporary holds one too.
             ;; Without the declaration it is a LispObject local, and the value
             ;; is boxed into it only to be unboxed again for the store -- one
             ;; allocation per store, which is the whole cost the raw storage
             ;; exists to remove.
             ,@(let ((k (%slot-raw-kind slot)))
                 (cond ((eql k 0) `((declare (fixnum ,tmp))))
                       ((eql k 1) `((declare (double-float ,tmp))))
                       ((eql k 2) `((declare (single-float ,tmp))))
                       ((eql k 3) `((declare (type (unsigned-byte 64) ,tmp))))))
             ;; An (unsigned-byte 64) local is checked when it is bound.
             ,@(unless (eql (%slot-raw-kind slot) 3)
                 (remove nil
                         (list (%slot-check-stmt tmp slot sname))))
             (%struct-set ,obj ,raw-index ,tmp ',sname)
             ,tmp)))))

(defun %register-standard-struct-accessor (acc raw-index slot sname)
  "Record ACC, the accessor of SLOT of the standard structure SNAME, for
   inlining at call sites (as RAW-INDEX) and, unless the slot is :READ-ONLY,
   for SETF. A read-only slot is read like any other, so its reads inline too;
   it only has no SETF expansion."
  (setf (gethash acc *struct-accessors*) raw-index)
  (setf (gethash acc *struct-accessor-owners*) sname)
  (let ((ty (getf (cddr slot) :type)))
    ;; The type a raw integer slot is stored as: its expansion when it was a DEFTYPE.
    (when (and ty (eql (%slot-raw-kind slot) 0))
      (setq ty (%deftype-slot-storage-type ty)))
    (if ty
        (setf (gethash acc *struct-accessor-types*) ty)
        (remhash acc *struct-accessor-types*)))
  (unless (getf (cddr slot) :read-only)
    (setf (gethash (%setf-key acc) *setf-expanders*)
          (%standard-struct-setf-expander raw-index slot sname))))

(defun %struct-accessors-proclamation (name version accessor-names slots)
  "For a standard structure NAME expanded by COMPILE-FILE at layout VERSION:
   the form that, when the fasl is loaded, records what this expansion recorded
   for the compiler (%LOAD-STRUCT-ACCESSORS). NIL outside COMPILE-FILE, and when
   a slot's type cannot be written into a fasl. SLOTS are the parsed slots, in
   the order ACCESSOR-NAMES names them; their initforms are left out."
  (when (and *compile-file-mode* (not *cross-compiling*))
    (let ((slots (mapcar (lambda (s)
                           (list (car s) nil
                                 :read-only (getf (cddr s) :read-only)
                                 :type (getf (cddr s) :type)))
                         slots)))
      (when (and (%fasl-dumpable-source-p slots)
                 (%fasl-dumpable-source-p accessor-names))
        `(proclaim '(%struct-accessors ,name ,version ,accessor-names ,slots))))))

(defun %load-struct-accessors (name version accessor-names slots)
  "The load-time half of %STRUCT-ACCESSORS-PROCLAMATION: what the DEFSTRUCT
   expansion records about NAME's layout and accessors."
  (setf (gethash name *struct-layout-versions*)
        (cons version (%struct-layout-signature slots)))
  (let ((raw (%struct-raw-layout slots)))
    (if raw
        (setf (gethash name *struct-raw-layouts*) (cons version raw))
        (remhash name *struct-raw-layouts*)))
  (loop for acc in accessor-names
        for s in slots
        for i from 0
        when acc
        do (%register-standard-struct-accessor
            acc (%pack-slot-index i version) s name)))

(defvar *struct-keyword-ctors* (make-hash-table :test #'eq :synchronized t)
  "Maps a DEFSTRUCT keyword-constructor symbol to (STRUCT-NAME KEYWORDS INITFORMS).
   A call whose keywords are all constant slot keywords can then be built at the
   call site (see %STRUCT-CTOR-DIRECT-FORM) instead of paying the &key call: an
   argument array plus the keyword scan, ~140 B a call. Standard (non-typed)
   structs only, and the constructor keeps its ordinary &key definition for
   APPLY, #' and non-constant keywords.")

(defvar *struct-boa-ctors* (make-hash-table :test #'eq :synchronized t)
  "Maps a standard DEFSTRUCT's BOA constructor whose lambda list is only required
   parameters, each naming a slot, to (STRUCT-NAME KEYWORDS INITFORMS SLOTS PARAMS):
   the first four are as in *STRUCT-KEYWORD-CTORS*, and PARAMS are the keywords of
   the slots the parameters name, in lambda-list order. A call with exactly that
   many arguments is the keyword call with the arguments paired to PARAMS, so it
   is built at the call site the same way (see %STRUCT-CTOR-DIRECT-FORM).")

(defun %register-struct-boa-ctor (ctor struct-name keywords initforms slots params)
  "Record CTOR as a BOA constructor of STRUCT-NAME that can be built at the call
   site; see *STRUCT-BOA-CTORS*. Called from the DEFSTRUCT expansion after the
   constructor's DEFUN, so a later DEFUN of the same name drops the entry."
  (setf (gethash ctor *struct-boa-ctors*)
        (list struct-name keywords initforms slots params)))

(defvar *typed-struct-keyword-ctors* (make-hash-table :test #'eq :synchronized t)
  "Maps the keyword constructor of a (:TYPE VECTOR) or (:TYPE LIST) structure to (STRUCT-NAME
   KEYWORDS INITFORMS SLOTS KIND TEMPLATE): the same call-site rewrite as *STRUCT-KEYWORD-CTORS*,
   whose result is (VECTOR ...) or (LIST ...) of the elements TEMPLATE describes (NIL for a
   position that holds NIL, (:QUOTE X) for the quoted name tag, (:S N) for slot N's value).
   Kept apart from the standard structures' table, whose users expect a (%MAKE-STRUCT ...).")

(defun %typed-ctor-registration (ctor name all-slots ctor-layout kind)
  "The form, emitted after the constructor's DEFUN, that records its call-site rewrite."
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (dotcl.cil-compiler::%register-typed-struct-keyword-ctor
      ',ctor ',name
      ',(mapcar (lambda (s) (intern (symbol-name (car s)) "KEYWORD")) all-slots)
      ',(mapcar #'cadr all-slots)
      ',(mapcar #'copy-list all-slots)
      ',kind
      ',(mapcar (lambda (elem)
                  (cond ((null elem) nil)
                        ((and (consp elem) (eq (car elem) :name)) (list :quote (cadr elem)))
                        ((and (consp elem) (eq (car elem) :slot))
                         (let ((pos (position (cadr elem) all-slots :key #'car)))
                           (if pos (list :s pos) nil)))
                        (t nil)))
                ctor-layout))))

(defun %register-typed-struct-keyword-ctor (ctor struct-name keywords initforms slots kind template)
  "Record CTOR as the keyword constructor of the typed structure STRUCT-NAME; see
   %REGISTER-STRUCT-KEYWORD-CTOR for when it is called."
  (setf (gethash ctor *typed-struct-keyword-ctors*)
        (list struct-name keywords initforms slots kind template)))

(defun %register-struct-keyword-ctor (ctor struct-name keywords initforms
                                      &optional slots)
  "Record CTOR as the keyword constructor of STRUCT-NAME. KEYWORDS and INITFORMS
   are in slot order. Called from the DEFSTRUCT expansion at compile and load
   time, after the constructor's own DEFUN, so a later DEFUN of the same name
   drops the entry again (COMPILE-DEFUN-TOPLEVEL).

   SLOTS is the parsed slot list, which the call-site rewrite needs to check
   each value against the slot's declared :TYPE the way the constructor's own
   DEFUN does. Optional because a FASL compiled before that was recorded calls
   this with four arguments; such an entry checks nothing, exactly as it did
   when it was written."
  (setf (gethash ctor *struct-keyword-ctors*)
        (list struct-name keywords initforms slots)))

(defvar *struct-predicates* (make-hash-table :test #'eq :synchronized t)
  "Maps the predicate of a standard (non-typed) DEFSTRUCT to the structure name. A call
   (PRED x) is compiled as (TYPEP x 'NAME), which is what the predicate's own DEFUN
   computes, without the call through the function cell. A later DEFUN of the same name
   drops the entry (COMPILE-DEFUN-TOPLEVEL).")

(defun %register-struct-predicate (pred struct-name)
  (setf (gethash pred *struct-predicates*) struct-name))

(defvar *clos-accessor-readers* (make-hash-table :test #'eq :synchronized t)
  "Set of symbols named by DEFCLASS :reader/:accessor; a compile-time HINT that a
   1-arg call is likely a simple slot reader, so compile-named-call emits the
   Runtime.ReaderFast fast path. Only a hint: ReaderFast re-checks the
   GF's SimpleReaderSlot flag at runtime, so a stale/over-broad entry only costs a
   wrapper call, never correctness.")

(defvar *gf-call-names* (make-hash-table :test #'eq :synchronized t)
  "Symbols named by DEFGENERIC / DEFMETHOD: a compile-time hint that a one-argument
   call of the name calls a generic function, so compile-named-call emits a call
   site cache (:GF-IC1). The cache checks at run time that it holds the function
   the name calls.")

(defvar *clos-accessor-writers* (make-hash-table :test #'eq :synchronized t)
  "Set of symbols named by DEFCLASS :writer/:accessor; the writer twin of
   *clos-accessor-readers*. A compile-time HINT that ((setf NAME) newval obj) is likely a
   simple slot write, so compile-named-call emits the Runtime.WriterIC inline cache.
   Only a hint: WriterIC re-checks the GF's SimpleWriterSlot flag at run time.")

(defun %load-clos-accessors (readers writers)
  "The load-time half of %CLOS-ACCESSORS-PROCLAMATION."
  (dolist (r readers) (when (and r (symbolp r)) (setf (gethash r *clos-accessor-readers*) t)))
  (dolist (w writers) (when (and w (symbolp w)) (setf (gethash w *clos-accessor-writers*) t))))

(defun %load-gf-call-names (names)
  "The load-time half of %GF-CALL-NAMES-PROCLAMATION."
  (dolist (n names) (when (and n (symbolp n)) (setf (gethash n *gf-call-names*) t))))

(defun %gf-call-names-proclamation (name)
  "Under COMPILE-FILE, the form that marks NAME in *GF-CALL-NAMES* again when the
   fasl is loaded. NIL elsewhere."
  (when (and name (symbolp name) *compile-file-mode* (not *cross-compiling*))
    `(proclaim '(%gf-call-names ,name))))

(defun %clos-accessors-proclamation (readers writers)
  "Under COMPILE-FILE, the form that registers the DEFCLASS reader and writer
   hints again when the fasl is loaded, so that code compiled later in an image
   that loaded the fasl gets the same call-site caches. NIL elsewhere."
  (let ((readers (remove-if-not #'symbolp readers))
        (writers (remove-if-not #'symbolp writers)))
    (when (and *compile-file-mode* (not *cross-compiling*) (or readers writers))
      `(proclaim '(%clos-accessors ,readers ,writers)))))

(defvar *setf-expansion-fns* (make-hash-table :test #'equal :synchronized t)
  "DEFINE-SETF-EXPANDER entries: accessor-name-string -> (lambda (place) -> 5 values)")

(defvar *get-setf-expansion-env* nil
  "While GET-SETF-EXPANSION runs, a list of the environment it was given.")

(defun %setf-expander-env ()
  "The &ENVIRONMENT of a DEFINE-SETF-EXPANDER expander: what GET-SETF-EXPANSION
   was given, else the compiler's current lexical environment."
  (if *get-setf-expansion-env*
      (car *get-setf-expansion-env*)
      (%lexical-macro-environment)))

;;; --- Setf-expander table key computation ---
;;; CL symbols (CAR, CDR, ELT, ...) use bare symbol-name to match the built-in
;;; registrations at the top of this file. Non-CL symbols use a qualified
;;; "PKG:NAME" key so that (defsetf L-MATH::ELT ...) does not clobber
;;; CL:ELT's setf-expander: otherwise l-math's expander body using
;;; (setf (cl:elt ...)) recurses infinitely into its own expander.
;;; Lookup must try the qualified key first, then fall back to the bare key.
(defun %setf-key (sym)
  (let ((pkg (and (symbolp sym) (symbol-package sym))))
    (if pkg
        (let ((pname (%package-physical-name pkg)))
          (if (or (string= pname "COMMON-LISP") (string= pname "CL"))
              (symbol-name sym)
              (concatenate 'string pname ":" (symbol-name sym))))
        (symbol-name sym))))

(defun %lookup-setf-expander (sym table)
  "Try qualified key first, fall back to bare symbol-name for CL inheritance.
   The bare name is also the key of the built-in expanders of CL accessors, so
   a symbol that shadows one of them (a package with its own ELT or GET) must
   not fall back: its place is its own (SETF name) function or expander."
  (or (gethash (%setf-key sym) table)
      (and (not (%shadows-cl-symbol-p sym))
           (gethash (symbol-name sym) table))))

(defun %shadows-cl-symbol-p (sym)
  "True when SYM is not a COMMON-LISP symbol but has the name of an external one."
  (let ((pkg (symbol-package sym)))
    (and pkg
         (not (member (package-name pkg) '("COMMON-LISP" "CL") :test #'string=))
         (let ((cl (find-package "COMMON-LISP")))
           (and cl
                (multiple-value-bind (s status) (find-symbol (symbol-name sym) cl)
                  (and (eq status :external) (not (eq s sym)))))))))

;; (setf (documentation x doc-type) new-value)
(setf (gethash "DOCUMENTATION" *setf-expanders*)
      (lambda (place value)
        (let ((obj (gensym "OBJ"))
              (doc-type (gensym "DOC-TYPE"))
              (tmp (gensym "V")))
          `(let* ((,obj ,(cadr place))
                  (,doc-type ,(caddr place))
                  (,tmp ,value))
             (funcall #'(setf documentation) ,tmp ,obj ,doc-type)
             ,tmp))))

;; (setf (char string index) char) -> Runtime.SetChar
(setf (gethash "CHAR" *setf-expanders*)
      (lambda (place value)
        ;; place = (char str idx), value = new-char
        `(%set-char ,(second place) ,(third place) ,value)))

(setf (gethash "SCHAR" *setf-expanders*)
      (lambda (place value)
        `(%set-char ,(second place) ,(third place) ,value)))

(setf (gethash "ELT" *setf-expanders*)
      (lambda (place value)
        `(%set-elt ,(second place) ,(third place) ,value)))

(setf (gethash "AREF" *setf-expanders*)
      (lambda (place value)
        `(%aref-set ,(cadr place) ,@(cddr place) ,value)))

(setf (gethash "SVREF" *setf-expanders*)
      (lambda (place value)
        ;; The store AREF makes: it takes a subscript known to be a fixnum raw, where
        ;; %SET-ELT (the generic sequence store) always builds a Fixnum for it.
        `(%aref-set ,(second place) ,(third place) ,value)))

(setf (gethash "FILL-POINTER" *setf-expanders*)
      (lambda (place value)
        `(%set-fill-pointer ,(second place) ,value)))

;; (setf (readtable-case rt) mode): delegate to %set-readtable-case for CL's
;; READTABLE-CASE, but a non-CL variant (e.g. eclector.readtable:readtable-case,
;; :shadow-ing cl:readtable-case with its own CLOS protocol) must not be hijacked by
;; the built-in expander: fall back to the place's own (setf ...) function (CLHS
;; 5.1.2.5). Same shape as COMPILER-MACRO-FUNCTION/MACRO-FUNCTION.
(setf (gethash "READTABLE-CASE" *setf-expanders*)
      (lambda (place value)
        (let ((fn-sym (first place)))
          (if (and (symbolp fn-sym)
                   (let ((pkg (symbol-package fn-sym)))
                     (and pkg (not (string= (package-name pkg) "COMMON-LISP")))))
              (let ((arg-temps (mapcar (lambda (a) (declare (ignore a)) (gensym "SETF-ARG"))
                                       (cdr place)))
                    (val-temp (gensym "SETF-VAL")))
                `(let* (,@(mapcar #'list arg-temps (cdr place))
                        (,val-temp ,value))
                   (funcall (function (setf ,fn-sym)) ,val-temp ,@arg-temps)))
              `(%set-readtable-case ,(second place) ,value)))))

(setf (gethash "LOGICAL-PATHNAME-TRANSLATIONS" *setf-expanders*)
      (lambda (place value)
        `(%set-logical-pathname-translations ,(second place) ,value)))

(setf (gethash "CLASS-NAME" *setf-expanders*)
      (lambda (place value)
        (let ((tmp (gensym "V")))
          `(let ((,tmp ,value))
             (funcall #'(setf class-name) ,tmp ,(second place))
             ,tmp))))

(setf (gethash "SBIT" *setf-expanders*)
      (lambda (place value)
        `(%aref-set (%check-sbit ,(cadr place)) ,@(cddr place) ,value)))

(setf (gethash "BIT" *setf-expanders*)
      (lambda (place value)
        `(%aref-set ,(cadr place) ,@(cddr place) ,value)))

(setf (gethash "ROW-MAJOR-AREF" *setf-expanders*)
      (lambda (place value)
        `(%set-row-major-aref ,(second place) ,(third place) ,value)))

(setf (gethash "SUBSEQ" *setf-expanders*)
      (lambda (place value)
        ;; (setf (subseq seq start end) new-seq)
        `(%set-subseq ,(second place) ,(third place) ,(fourth place) ,value)))

(setf (gethash "GETF" *setf-expanders*)
      (lambda (place value)
        ;; (setf (getf plist-place indicator [default]) value)
        ;; CL spec: evaluate plist-place subforms, then indicator,
        ;; then default (for side effects only), then value, L->R, once each.
        (let* ((plist-place (second place))
               (indicator (third place))
               (default (fourth place))
               (ind-var (gensym "IND"))
               (val-var (gensym "VAL")))
          (multiple-value-bind (temps vals stores setter getter)
              (%get-setf-expansion plist-place)
            `(let* (,@(mapcar #'list temps vals)
                    (,ind-var ,indicator)
                    ,@(when default `((,(gensym "DEF") ,default)))
                    (,val-var ,value))
               (let ((,(car stores) (%putf ,getter ,ind-var ,val-var)))
                 ,setter)
               ,val-var)))))

;;; GETF proper 5-value setf expansion.
;;; The *setf-expanders* entry above is used by (setf ...) directly, but
;;; psetf/incf/rotatef use %get-setf-expansion -> *setf-expansion-fns* lookup.
;;; Without this entry, the fallback wraps plist-place in a gensym temp and
;;; the setter writes to the temp instead of the original variable.
(setf (gethash "GETF" *setf-expansion-fns*)
      (lambda (place)
        (let* ((plist-place (second place))
               (indicator-form (third place))
               (default-form (fourth place))
               (ind-var (gensym "IND"))
               (s (gensym "STORE")))
          (multiple-value-bind (pl-temps pl-vals pl-stores pl-setter pl-getter)
              (%get-setf-expansion plist-place)
            (let* ((pl-store (car pl-stores))
                   ;; CLHS evaluation order: plist-subforms, then indicator,
                   ;; then default (for side effects), then new-value.
                   ;; So pl-temps/pl-vals come FIRST, ind-var/def after.
                   (def-var (when default-form (gensym "DEF")))
                   (my-temps (if def-var
                                 (append pl-temps (list ind-var def-var))
                                 (append pl-temps (list ind-var))))
                   (my-vals (if def-var
                                (append pl-vals (list indicator-form default-form))
                                (append pl-vals (list indicator-form)))))
              (values my-temps
                      my-vals
                      (list s)
                      `(let ((,pl-store (%putf ,pl-getter ,ind-var ,s)))
                         ,pl-setter)
                      (if def-var
                          `(getf ,pl-getter ,ind-var ,def-var)
                          `(getf ,pl-getter ,ind-var))))))))

(setf (gethash "SYMBOL-PLIST" *setf-expanders*)
      (lambda (place value)
        (let ((sym (gensym "SYM"))
              (v (gensym "V")))
          `(let* ((,sym ,(second place))
                  (,v ,value))
             (funcall #'(setf symbol-plist) ,v ,sym)
             ,v))))

(setf (gethash "GET" *setf-expanders*)
      (lambda (place value)
        ;; (setf (get sym indicator &optional default) value)
        ;; Default form must be evaluated for side effects (per CLHS)
        (let ((default-form (fourth place)))
          `((lambda (v s k)
              ,@(when default-form `(,default-form))
              (funcall #'(setf get) v s k) v)
            ,value ,(second place) ,(third place)))))

(setf (gethash "FIND-CLASS" *setf-expanders*)
      (lambda (place value)
        ;; (setf (find-class name &optional errorp env) class)
        ;; Must evaluate errorp/env for side effects even though they're unused
        (let ((extra-args (cddr place)))
          (if extra-args
              `(let ((%v ,value) (%n ,(second place)))
                 ,@extra-args  ; evaluate for side effects
                 (funcall #'(setf find-class) %v %n) %v)
              `((lambda (v n) (funcall #'(setf find-class) v n) v) ,value ,(second place))))))

(defun macro-key-for-symbol (sym)
  "Return key for *macros*; the symbol itself (identity-based lookup)."
  sym)

(setf (gethash "MACRO-FUNCTION" *setf-expanders*)
      (lambda (place value)
        ;; (setf (macro-function name) fn)
        ;; Update both C# _macroFunctions and *macros* Lisp table
        ;; protect CL macros from foreign package overwrite
        ;; A non-CL shadow (e.g. SB-XC:MACRO-FUNCTION) must not touch dotcl's
        ;; *macros* table (the stored lambda may call cl:macro-function, which
        ;; would then return itself: infinite recursion). But it is still a
        ;; real store: delegate to the CLHS 5.1.2.5 default expansion
        ;; (funcall #'(setf fn) value args...) so a user-defined
        ;; (defun (setf pkg:macro-function) ...), SBCL's XC writes its
        ;; globaldb through exactly that, actually runs.
        (let ((fn-sym (first place))
              ;; (macro-function name &optional environment): the optional
              ;; environment subform is a place subform and must be evaluated
              ;; for effect (CLHS 5.1.1.1 left-to-right place-subform evaluation),
              ;; even though dotcl's macro table does not key on it. Dropping it
              ;; silently lost the side effects of e.g.
              ;; (setf (macro-function n (progn (incf i) nil)) f): see ANSI
              ;; MACRO-FUNCTION.15.
              (env-form (caddr place)))
          (if (and (symbolp fn-sym)
                   (let ((pkg (symbol-package fn-sym)))
                     (and pkg (not (string= (package-name pkg) "COMMON-LISP")))))
              ;; Non-CL variant (e.g. SB-XC:MACRO-FUNCTION): bypass dotcl's
              ;; macro tables, call the place's own setf function instead.
              (let ((arg-temps (mapcar (lambda (a) (declare (ignore a)) (gensym "SETF-ARG"))
                                       (cdr place)))
                    (val-temp (gensym "SETF-VAL")))
                `(let* (,@(mapcar #'list arg-temps (cdr place))
                        (,val-temp ,value))
                   (funcall (function (setf ,fn-sym)) ,val-temp ,@arg-temps)))
              ;; Normal CL:MACRO-FUNCTION setf
              `(let* ((n ,(second place))
                      ,@(when env-form `((,(gensym "ENV") ,env-form)))
                      (v ,value))
                 (unless (functionp v)
                   (error 'type-error :datum v :expected-type 'function))
                 (let ((mkey (macro-key-for-symbol n)))
                   ;; skip if CL macro already registered, except while cross-compiling
                   (if (and (not *cross-compiling*)
                            (let ((pkg (symbol-package n)))
                              (and pkg (string= (package-name pkg) "COMMON-LISP")))
                            (gethash mkey *macros*))
                       v  ;; CL macro already registered; don't overwrite
                       (progn
                         (%register-macro-function-rt n v)
                         (setf (gethash mkey *macros*)
                               (let ((fn v)) (lambda (form) (funcall fn form nil))))
                         v))))))))

(setf (gethash "FDEFINITION" *setf-expanders*)
      (lambda (place value)
        `(%set-fdefinition ,(second place) ,value)))

(setf (gethash "SYMBOL-FUNCTION" *setf-expanders*)
      (lambda (place value)
        (let ((sym-var (gensym "SYM"))
              (val-var (gensym "VAL")))
          `(let ((,sym-var ,(second place))
                 (,val-var ,value))
             (unless (symbolp ,sym-var)
               (error 'type-error :datum ,sym-var :expected-type 'symbol))
             (%set-fdefinition ,sym-var ,val-var)))))

;; (setf (compiler-macro-function name) fn): delegate to %register-compiler-macro-rt.
;; A non-CL variant (e.g. SB-XC:COMPILER-MACRO-FUNCTION) must not touch dotcl's
;; compiler-macro table: delegate to the place's own setf function instead,
;; same as the MACRO-FUNCTION expander above.
(setf (gethash "COMPILER-MACRO-FUNCTION" *setf-expanders*)
      (lambda (place value)
        (let ((fn-sym (first place)))
          (if (and (symbolp fn-sym)
                   (let ((pkg (symbol-package fn-sym)))
                     (and pkg (not (string= (package-name pkg) "COMMON-LISP")))))
              (let ((arg-temps (mapcar (lambda (a) (declare (ignore a)) (gensym "SETF-ARG"))
                                       (cdr place)))
                    (val-temp (gensym "SETF-VAL")))
                `(let* (,@(mapcar #'list arg-temps (cdr place))
                        (,val-temp ,value))
                   (funcall (function (setf ,fn-sym)) ,val-temp ,@arg-temps)))
              `(%register-compiler-macro-rt ,(second place) ,value)))))

;;; (setf (the type place) value) -> (setf place value)
;;; CLHS requires THE to be a valid setf place; strip the type annotation.
(setf (gethash "THE" *setf-expanders*)
      (lambda (place value)
        (unless (and (consp (cdr place)) (consp (cddr place)) (null (cdddr place)))
          (error 'program-error :format-control "SETF of THE: ~S is not (THE type place)" :format-arguments (list place)))
        `(setf ,(third place) ,value)))

;;; setf for car/cdr and compound cXXXr forms.
;;; CLHS 5.1.1.1: the cons subform is evaluated once, before the value form,
;;; and the value form is evaluated exactly once.
(defun %setf-arg-constant-p (form)
  "Is FORM, an argument of a SETF place, a constant whose value no other form
   can change, so the SETF expansion may use it as is instead of binding it to a
   temp first: a self-evaluating object other than a symbol, a keyword, T, NIL,
   or a QUOTE form."
  (or (and (atom form) (not (symbolp form)))
      (keywordp form)
      (eq form t)
      (null form)
      (and (consp form) (eq (car form) 'quote)
           (consp (cdr form)) (null (cddr form)))))

(defun %setf-cons-cell (setter obj-form value)
  (let ((obj (gensym "OBJ")) (v (gensym "V")))
    `(let* ((,obj ,obj-form)
            (,v ,value))
       (,setter ,obj ,v)
       ,v)))
(setf (gethash "CAR" *setf-expanders*)
      (lambda (place value) (%setf-cons-cell 'rplaca (second place) value)))
(setf (gethash "CDR" *setf-expanders*)
      (lambda (place value) (%setf-cons-cell 'rplacd (second place) value)))
(setf (gethash "FIRST" *setf-expanders*)
      (lambda (place value) (%setf-cons-cell 'rplaca (second place) value)))
(setf (gethash "REST" *setf-expanders*)
      (lambda (place value) (%setf-cons-cell 'rplacd (second place) value)))

;; .NET interop: (setf (dotnet:invoke obj "Prop") v) -> property/field set
;; (setf (dotnet:invoke obj "Item" idx) v) -> indexed property set
;; Symbol intern is deferred to expansion time so SBCL host (cross-compile)
;; can read this file without the DOTNET package existing.
(setf (gethash "DOTNET:INVOKE" *setf-expanders*)
      (lambda (place value)
        `(,(intern "%SET-INVOKE" (find-package "DOTNET"))
          ,@(rest place) ,value)))
(setf (gethash "DOTNET:STATIC" *setf-expanders*)
      (lambda (place value)
        `(,(intern "%SET-STATIC" (find-package "DOTNET"))
          ,@(rest place) ,value)))
;; (setf (dotnet:-> obj step... "Prop") v): the chain's last step is the place;
;; everything before it just navigates. (setf (dotnet:-> o ("Item" 3)) v) sets an
;; indexed property, matching the dotnet:invoke expander above.
(setf (gethash "DOTNET:->" *setf-expanders*)
      (lambda (place value)
        (let* ((steps (cddr place))
               (last-step (car (last steps)))
               (prefix (butlast steps))
               (chain (intern "->" (find-package "DOTNET")))
               (set-invoke (intern "%SET-INVOKE" (find-package "DOTNET"))))
          (if (consp last-step)
              `(,set-invoke (,chain ,(second place) ,@prefix)
                            ,(%dotnet-member-name (car last-step)) ,@(cdr last-step) ,value)
              `(,set-invoke (,chain ,(second place) ,@prefix)
                            ,(%dotnet-member-name last-step) ,value)))))
;; cXXr: (setf (caar x) v) -> (progn (rplaca (car x) v) v)
(dolist (spec '(("CAAR" car car) ("CADR" car cdr) ("CDAR" cdr car) ("CDDR" cdr cdr)
               ("CAAAR" car car car) ("CAADR" car car cdr) ("CADAR" car cdr car)
               ("CADDR" car cdr cdr) ("CDAAR" cdr car car) ("CDADR" cdr car cdr)
               ("CDDAR" cdr cdr car) ("CDDDR" cdr cdr cdr)
               ("CAAAAR" car car car car) ("CAAADR" car car car cdr)
               ("CAADAR" car car cdr car) ("CAADDR" car car cdr cdr)
               ("CADAAR" car cdr car car) ("CADADR" car cdr car cdr)
               ("CADDAR" car cdr cdr car) ("CADDDR" car cdr cdr cdr)
               ("CDAAAR" cdr car car car) ("CDAADR" cdr car car cdr)
               ("CDADAR" cdr car cdr car) ("CDADDR" cdr car cdr cdr)
               ("CDDAAR" cdr cdr car car) ("CDDADR" cdr cdr car cdr)
               ("CDDDAR" cdr cdr cdr car) ("CDDDDR" cdr cdr cdr cdr)))
  (let* ((name (car spec))
         (ops (cdr spec))
         (setter (if (eq (car ops) 'car) 'rplaca 'rplacd))
         (inner-ops (cdr ops)))
    ;; Build the inner access chain: (car (cdr (car x))) etc.
    (setf (gethash name *setf-expanders*)
          (let ((s setter) (io inner-ops))
            (lambda (place value)
              (let ((inner (second place)))
                (dolist (op (reverse io))
                  (setf inner (list op inner)))
                (%setf-cons-cell s inner value)))))))

;; second through tenth
(dolist (pair '(("SECOND" car cdr) ("THIRD" car cdr cdr) ("FOURTH" car cdr cdr cdr)
               ("FIFTH" car cddddr) ("SIXTH" car cdr cddddr)
               ("SEVENTH" car cdr cdr cddddr) ("EIGHTH" car cdr cdr cdr cddddr)
               ("NINTH" car cddddr cddddr) ("TENTH" car cdr cddddr cddddr)))
  (let* ((name (car pair))
         (ops (cdr pair)))
    (setf (gethash name *setf-expanders*)
          (let ((captured-ops ops))
            (lambda (place value)
              ;; Build (setf (cadr x) v) etc. by wrapping inner ops then using (setf (caXr ...) v)
              (let ((inner (second place)))
                ;; Apply all but the first op from inside out
                (dolist (op (reverse (cdr captured-ops)))
                  (setf inner (list op inner)))
                (%setf-cons-cell (if (eq (car captured-ops) 'car) 'rplaca 'rplacd)
                                 inner value)))))))

;; (setf (nth n list) val)
(setf (gethash "NTH" *setf-expanders*)
      (lambda (place value)
        (let ((n-var (gensym "N"))
              (list-var (gensym "LIST"))
              (val-var (gensym "VAL")))
          `(let ((,n-var ,(second place))
                 (,list-var ,(third place))
                 (,val-var ,value))
             (rplaca (nthcdr ,n-var ,list-var) ,val-var)
             ,val-var))))

;;; A byte specifier written (byte SIZE POS) with literal integers needs no
;;; evaluation order care and no temporary: leaving it in the expansion lets the
;;; compiler turn the DPB into plain integer arithmetic.
(defun %literal-byte-spec-form-p (f)
  (and (consp f) (eq (car f) 'byte) (consp (cdr f)) (consp (cddr f)) (null (cdddr f))
       (integerp (cadr f)) (integerp (caddr f)) (<= 0 (cadr f)) (<= 0 (caddr f))))

;;; LDB: (setf (ldb bytespec int-place) new-val)
;;; -> (setf int-place (dpb new-val bytespec int-place))
;;; LDB setf: (setf (ldb bytespec int-place) new-val)
;;; Must evaluate bytespec subforms, then int-place subforms, then new-val,
;;; each exactly once and in left-to-right order.
(setf (gethash "LDB" *setf-expanders*)
      (lambda (place value)
        (let* ((bytespec-form (second place))
               (int-place (third place))
               (literal (%literal-byte-spec-form-p bytespec-form))
               (bs-var (if literal bytespec-form (gensym "BS")))
               (val-var (gensym "VAL")))
          (if (symbolp int-place)
              ;; Simple variable place
              `(let* (,@(unless literal `((,bs-var ,bytespec-form)))
                      (,val-var ,value))
                 (setq ,int-place (dpb ,val-var ,bs-var ,int-place))
                 ,val-var)
              ;; Compound place: capture subforms in temps for correct eval order
              (let* ((head (car int-place))
                     (args (cdr int-place))
                     (temps (mapcar (lambda (a) (declare (ignore a)) (gensym "T")) args))
                     (bindings (mapcar #'list temps args))
                     (captured-place `(,head ,@temps)))
                `(let* (,@(unless literal `((,bs-var ,bytespec-form)))
                        ,@bindings
                        (,val-var ,value))
                   (setf ,captured-place (dpb ,val-var ,bs-var ,captured-place))
                   ,val-var))))))

;;; MASK-FIELD setf: (setf (mask-field bytespec int-place) new-val)
;;; Same evaluation order requirements as LDB.
(setf (gethash "MASK-FIELD" *setf-expanders*)
      (lambda (place value)
        (let* ((bytespec-form (second place))
               (int-place (third place))
               (bs-var (gensym "BS"))
               (val-var (gensym "VAL")))
          (if (symbolp int-place)
              `(let* ((,bs-var ,bytespec-form)
                      (,val-var ,value))
                 (setq ,int-place (deposit-field ,val-var ,bs-var ,int-place))
                 ,val-var)
              (let* ((head (car int-place))
                     (args (cdr int-place))
                     (temps (mapcar (lambda (a) (declare (ignore a)) (gensym "T")) args))
                     (bindings (mapcar #'list temps args))
                     (captured-place `(,head ,@temps)))
                `(let* ((,bs-var ,bytespec-form)
                        ,@bindings
                        (,val-var ,value))
                   (setf ,captured-place (deposit-field ,val-var ,bs-var ,captured-place))
                   ,val-var))))))

;;; LDB/MASK-FIELD proper 5-value setf expansion (define-setf-expander protocol).
;;; The *setf-expanders* entries above handle the 2-arg (place value) form used
;;; by (setf ...) when *setf-expansion-fns* has no entry.  But psetf/rotatef/incf
;;; call %get-setf-expansion, which checks *setf-expansion-fns* first.  If LDB is
;;; only in *setf-expanders*, %get-setf-expansion wraps ALL place args in gensym
;;; temps before calling the expander, so int-place becomes a gensym temp and the
;;; generated (setq #:temp x) writes to the temp, not to the original variable.
;;; Registering in *setf-expansion-fns* lets %get-setf-expansion call the
;;; expander with the original place form and receive proper 5 values back.
(setf (gethash "LDB" *setf-expansion-fns*)
      (lambda (place)
        (let* ((bytespec-form (second place))
               (int-place (third place))
               (literal (%literal-byte-spec-form-p bytespec-form))
               (bs (if literal bytespec-form (gensym "BS")))
               (s (gensym "STORE")))
          (if (symbolp int-place)
              ;; Simple variable: no extra temps needed for int-place itself
              (values (if literal '() (list bs))
                      (if literal '() (list bytespec-form))
                      (list s)
                      ;; The store form returns the value stored, the byte, not
                      ;; the new integer (INCF of a field returns the field).
                      `(progn (setq ,int-place (dpb ,s ,bs ,int-place)) ,s)
                      `(ldb ,bs ,int-place))
              ;; Compound place: recursively expand int-place so its subforms
              ;; are also evaluated exactly once
              (multiple-value-bind (int-temps int-vals int-stores int-setter int-getter)
                  (%get-setf-expansion int-place)
                (let ((int-store (car int-stores)))
                  (values (if literal int-temps (cons bs int-temps))
                          (if literal int-vals (cons bytespec-form int-vals))
                          (list s)
                          `(progn (let ((,int-store (dpb ,s ,bs ,int-getter)))
                                    ,int-setter)
                                  ,s)
                          `(ldb ,bs ,int-getter))))))))

(setf (gethash "MASK-FIELD" *setf-expansion-fns*)
      (lambda (place)
        (let* ((bytespec-form (second place))
               (int-place (third place))
               (bs (gensym "BS"))
               (s (gensym "STORE")))
          (if (symbolp int-place)
              (values (list bs)
                      (list bytespec-form)
                      (list s)
                      `(progn (setq ,int-place (deposit-field ,s ,bs ,int-place)) ,s)
                      `(mask-field ,bs ,int-place))
              (multiple-value-bind (int-temps int-vals int-stores int-setter int-getter)
                  (%get-setf-expansion int-place)
                (let ((int-store (car int-stores)))
                  (values (cons bs int-temps)
                          (cons bytespec-form int-vals)
                          (list s)
                          `(progn (let ((,int-store (deposit-field ,s ,bs ,int-getter)))
                                    ,int-setter)
                                  ,s)
                          `(mask-field ,bs ,int-getter))))))))

;;; --- setf ---
(defun %check-even-args (form)
  "Signal a PROGRAM-ERROR when the pairs macro FORM (SETF, PSETQ, PSETF) has an odd number of arguments."
  (let ((args (cdr form)))
    (when (or (not (listp args)) (oddp (length args)))
      (error 'program-error
             :format-control "~S: odd number of arguments: ~S"
             :format-arguments (list (car form) form)))))

(setf (gethash 'setf *macros*)
      (lambda (form)
        ;; (setf place1 val1 place2 val2 ...)
        (%check-even-args form)
        (let ((pairs (cdr form)))
          (if (= (length pairs) 2)
              ;; Single pair
              (let ((place (first pairs))
                    (value (second pairs)))
                (cond
                  ((symbolp place)
                   ;; Check for symbol-macro: (setf y ...) where y is a symbol-macro
                   (let ((sm-exp (lookup-symbol-macro place)))
                     (if sm-exp
                         (if (or (symbolp sm-exp) (consp sm-exp))
                             `(setf ,sm-exp ,value)
                             ;; Signalled when run, not when expanded: a SETF that
                             ;; is compiled but never run must still compile.
                             `(error 'program-error
                                     :format-control "SETF: the symbol macro ~S expands to ~S, which is not a place"
                                     :format-arguments '(,place ,sm-exp)))
                         `(setq ,place ,value))))
                  ((and (consp place) (eq (car place) 'car))
                   ;; CLHS 5.1.1.1: the place subform is evaluated (into a temp)
                   ;; BEFORE the value form. Binding value first and re-evaluating
                   ;; the subform in rplaca reversed that: (setf (car x) (setf x ..))
                   ;; then stored into the NEW x, self-referencing.
                   (let ((obj (gensym "OBJ")) (tmp (gensym "V")))
                     `(let* ((,obj ,(cadr place))
                             (,tmp ,value))
                        (rplaca ,obj ,tmp)
                        ,tmp)))
                  ((and (consp place) (eq (car place) 'cdr))
                   (let ((obj (gensym "OBJ")) (tmp (gensym "V")))
                     `(let* ((,obj ,(cadr place))
                             (,tmp ,value))
                        (rplacd ,obj ,tmp)
                        ,tmp)))
                  ((and (consp place) (eq (car place) 'nth))
                   (let ((n-var (gensym "N"))
                         (list-var (gensym "LIST"))
                         (val-var (gensym "VAL")))
                     `(let ((,n-var ,(cadr place))
                            (,list-var ,(caddr place))
                            (,val-var ,value))
                        (rplaca (nthcdr ,n-var ,list-var) ,val-var)
                        ,val-var)))
                  ((and (consp place) (eq (car place) 'gethash))
                   ;; (setf (gethash key table [default]) value)
                   ;; CL spec: evaluate key, table, default (for side effects), value in order
                   (let ((key-var (gensym "KEY"))
                         (table-var (gensym "TABLE"))
                         (val-var (gensym "VAL")))
                     `(let ((,key-var ,(cadr place))
                            (,table-var ,(caddr place)))
                        ,@(when (cadddr place)
                            `(,(cadddr place)))
                        (let ((,val-var ,value))
                          (puthash ,key-var ,table-var ,val-var)))))
                  ((and (consp place) (eq (car place) 'cadr))
                   ;; Subform-before-value (see car/cdr above).
                   (let ((obj (gensym "OBJ")) (tmp (gensym "V")))
                     `(let* ((,obj ,(cadr place))
                             (,tmp ,value))
                        (rplaca (cdr ,obj) ,tmp)
                        ,tmp)))
                  ((and (consp place) (eq (car place) 'cdar))
                   (let ((obj (gensym "OBJ")) (tmp (gensym "V")))
                     `(let* ((,obj ,(cadr place))
                             (,tmp ,value))
                        (rplacd (car ,obj) ,tmp)
                        ,tmp)))
                  ;; (setf (the type place) val) -> (setf place val)
                  ((and (consp place) (eq (car place) 'the))
                   (unless (and (consp (cdr place)) (consp (cddr place)) (null (cdddr place)))
                     (error 'program-error :format-control "SETF of THE: ~S is not (THE type place)" :format-arguments (list place)))
                   `(setf ,(caddr place) ,value))
                  ;; (setf (values p1 p2 ...) expr): assign each value to each place.
                  ;; CLHS 5.1.2.3 / 5.1.1.1: the SUBFORMS of every place are evaluated
                  ;; left-to-right FIRST, then the value form, then the stores happen.
                  ;; (Binding each place's get-setf-expansion temps up front gives that
                  ;; order; the old code ran the value form before touching the places,
                  ;; so a place's index side effect happened after the value: ANSI
                  ;; SETF-VALUES.5.)
                  ((and (consp place) (eq (car place) 'values))
                   (let* ((places (cdr place)))
                     (if (null places)
                         ;; No places: the value form is evaluated and no value returned
                         ;; (CLHS 5.1.2.3: as many values as there are places).
                         `(progn ,value (values))
                         ;; CLHS 5.1.2.3: each TOP-LEVEL place consumes exactly one
                         ;; value of the form. Evaluate every place's SUBFORMS
                         ;; left-to-right FIRST (get-setf-expansion temps; ANSI
                         ;; SETF-VALUES.5), then the value form, then store. A place
                         ;; that is itself (values ..) has several store vars: bind the
                         ;; FIRST of them to this place's single incoming value and the
                         ;; rest to NIL, so a nested (values b c) sets b and leaves c
                         ;; NIL (ANSI VALUES.20/21).
                         (let* ((exps (mapcar (lambda (p)
                                                (multiple-value-list (%get-setf-expansion p)))
                                              places))
                                (all-temp-binds
                                  (loop for e in exps
                                        append (mapcar #'list (first e) (second e))))
                                ;; one incoming value var per top-level place
                                (in-vars (mapcar (lambda (p) (declare (ignore p)) (gensym "VAL"))
                                                 places)))
                           `(let* ,all-temp-binds
                              (multiple-value-bind ,in-vars ,value
                                ,@(mapcar
                                   (lambda (e in-var)
                                     (let* ((stores (third e))   ; >=1 store vars
                                            (setter (fourth e)))
                                       ;; first store = incoming value, rest = nil
                                       `(let* ,(cons (list (car stores) in-var)
                                                     (mapcar (lambda (s) (list s nil))
                                                             (cdr stores)))
                                          ,setter)))
                                   exps in-vars)
                                (values ,@in-vars)))))))
                  ;; (setf (apply #'fn arg1 ... rest-list) val)
                  ;; -> (apply #'(setf fn) val arg1 ... rest-list)
                  ;; CLHS 5.1.1.1: evaluate the place subforms (args) left-to-right,
                  ;; THEN value, before the store. Binding value first (the naive
                  ;; `(apply ... ,value ,@args)) reversed that order, so stash
                  ;; the args then value into temps.
                  ((and (consp place) (eq (car place) 'apply))
                   (let* ((fn-form (cadr place))
                          (args (cddr place))
                          (fn-name (if (and (consp fn-form) (eq (car fn-form) 'function))
                                       (cadr fn-form)
                                       fn-form))
                          (arg-temps (mapcar (lambda (a) (declare (ignore a)) (gensym "APPLY-ARG")) args))
                          (val-temp (gensym "APPLY-VAL")))
                     `(let* (,@(mapcar #'list arg-temps args)
                             (,val-temp ,value))
                        (apply (function (setf ,fn-name)) ,val-temp ,@arg-temps))))
                  ;; (setf (slot-value obj 'name) val)
                  ((and (consp place) (eq (car place) 'slot-value))
                   `(%set-slot-value ,(cadr place) ,(caddr place) ,value))
                  ;; (setf (get symbol indicator &optional default) val)
                  ;; Per CLHS 5.1.1.1: evaluate place subforms left-to-right, then value
                  ((and (consp place) (eq (car place) 'get))
                   (let ((sym-var (gensym "SYM"))
                         (ind-var (gensym "IND"))
                         (val-var (gensym "VAL"))
                         (default-form (cadddr place)))
                     `(let* ((,sym-var ,(cadr place))
                             (,ind-var ,(caddr place))
                             ,@(when default-form `((,(gensym "DEF") ,default-form)))
                             (,val-var ,value))
                        (put-prop ,sym-var ,ind-var ,val-var))))
                  ;; (setf (aref array index...) val): multi-index supported
                  ((and (consp place) (eq (car place) 'aref))
                   `(%aref-set ,(cadr place) ,@(cddr place) ,value))
                  ;; (setf (char string index) val)
                  ((and (consp place) (eq (car place) 'char))
                   `(%char-set ,(cadr place) ,(caddr place) ,value))
                  ;; (setf (symbol-value sym) val)
                  ((and (consp place) (eq (car place) 'symbol-value))
                   `(%set-symbol-value ,(cadr place) ,value))
                  ;; (setf (acc obj) v) for a slot of a (:type vector) structure: the AREF store
                  ;; the setter's DEFUN computes, so the value is not boxed for a call.
                  ((and (consp place) (symbolp (car place))
                        (dotcl.cil-compiler::%typed-vector-struct-write-index place))
                   `(%aref-set ,(cadr place)
                               ,(dotcl.cil-compiler::%typed-vector-struct-write-index place)
                               ,value))
                  ;; Local (setf sym) function in scope: call it per CLHS 5.1.2.9.
                  ;; Returns what the setter function returns (not necessarily value).
                  ;; FUNCALL of #'(SETF sym) rather than the bare ((SETF sym) ...)
                  ;; form, for the reason given at the DEFCLASS accessor expander
                  ;; below: a compound form's operator has to be a symbol or a
                  ;; lambda expression. #'(SETF sym) still names the lexical
                  ;; binding here, so the function called is the same one.
                  ((and (consp place) (symbolp (car place))
                        (local-function-entry (list 'setf (car place))))
                   `(funcall #'(setf ,(car place)) ,value ,@(cdr place)))
                  ;; DEFINE-SETF-EXPANDER entries: use 5-value protocol.
                  ;; Package-aware lookup: qualified key first (e.g.
                  ;; "L-MATH:ELT") then bare "ELT" for CL inheritance.
                  ((and (consp place)
                        (symbolp (car place))
                        (%lookup-setf-expander (car place) *setf-expansion-fns*))
                   (let ((dse-fn (%lookup-setf-expander (car place) *setf-expansion-fns*)))
                     (multiple-value-bind (temps vals stores setter getter)
                         (funcall dse-fn place)
                       (declare (ignore getter))
                       (if (= (length stores) 1)
                           `(let* (,@(mapcar #'list temps vals)
                                   (,(car stores) ,value))
                              ,setter
                              ,(car stores))
                           ;; The storing form returns the values of the
                           ;; store variables, so its values are the result.
                           `(let* (,@(mapcar #'list temps vals))
                              (multiple-value-bind ,stores ,value
                                ,setter))))))
                  ;; Custom setf expander lookup (package-aware)
                  ((and (consp place)
                        (symbolp (car place))
                        (%lookup-setf-expander (car place) *setf-expanders*))
                   (let ((expander (%lookup-setf-expander (car place) *setf-expanders*)))
                     (funcall expander place value)))
                  ;; Try macroexpanding the place (for defmacro/macrolet-defined accessors)
                  ;; This must come before the (SETF fn) fallback so macro-accessors work
                  ((and (consp place) (symbolp (car place))
                        (find-macro-expander (car place)))
                   (let ((expander (find-macro-expander (car place))))
                     `(setf ,(funcall expander place) ,value)))
                  ;; Fallback: try (setf accessor) function (CLOS generic setf).
                  ;; CLHS 5.1.2.5: (setf (f arg...) val) expands to
                  ;; (funcall #'(setf f) val arg...), and the value of the SETF form
                  ;; is the value(s) returned by that call: NOT a re-returned copy
                  ;; of val. Returning val truncated a (setf f) whose function does
                  ;; more than echo its first arg (ANSI FDEFINITION.5: #'(setf sym)
                  ;; bound to CONS must yield (val . arg)).
                  ;; Emit the funcall form (not the bare ((setf f) val args) operator
                  ;; form): the funcall form is the de-facto standard (SBCL/CCL/ECL/ABCL)
                  ;; that code walkers handle, and the bare operator-list form trips
                  ;; them up (iterate minimize). The place args are bound
                  ;; left-to-right into temps and the value is evaluated after
                  ;; them, as the first argument of the FUNCALL, so evaluation
                  ;; order is CLHS 5.1.1.1-correct: the remaining arguments are
                  ;; only temps (or constants, which need no temp). Passing the
                  ;; value form itself rather than a temp keeps what is known
                  ;; about it (its type, its range) when the call is
                  ;; substituted for an INLINE (SETF F).
                  ((and (consp place) (symbolp (car place)))
                   (let* ((arg-temps (mapcar (lambda (a)
                                               (if (%setf-arg-constant-p a) a (gensym "SETF-ARG")))
                                             (cdr place)))
                          (bindings (loop for tmp in arg-temps
                                          for a in (cdr place)
                                          unless (eq tmp a) collect (list tmp a)))
                          (call `(funcall (function (setf ,(car place))) ,value ,@arg-temps)))
                     (if bindings
                         `(let* ,bindings ,call)
                         call)))
                  (t (error 'program-error :format-control "SETF: ~S is not a place" :format-arguments (list place)))))
              ;; Multi-pair
              (let ((result '()))
                (loop while pairs
                      do (push `(setf ,(pop pairs) ,(pop pairs)) result))
                `(progn ,@(nreverse result)))))))

;;; --- defsetf ---
(setf (gethash 'defsetf *macros*)
      (lambda (form)
        ;; Short form: (defsetf accessor updater)
        ;; Long form:  (defsetf accessor (params...) (store-var) body...)
        (let ((accessor (cadr form))
              (rest (cddr form)))
          (if (and rest (symbolp (car rest)))
              ;; Short form: (defsetf accessor updater)
              ;; -> (setf (accessor args...) val) expands to (updater args... val)
              (let ((updater (car rest)))
                `(progn
                   (eval-when (:compile-toplevel :load-toplevel :execute)
                     ;; Register under the package-qualified key so a defsetf on
                     ;; a shadowed accessor (e.g. L-MATH::ELT) does not clobber
                     ;; CL:ELT's built-in expander.
                     (setf (gethash ,(%setf-key accessor) *setf-expanders*)
                           (lambda (place value)
                             (let ((args (cdr place)))
                               (append (list ',updater) args (list value))))))
                   ,@(when (stringp (cadr rest))
                       `((funcall #'(setf documentation) ,(cadr rest) ',accessor 'setf)))
                   ',accessor))
              ;; Long form: (defsetf accessor (params...) (store-vars) body...)
              ;; CL spec: params are bound to gensyms; let* ensures left-to-right eval.
              ;; Multiple store-vars use multiple-value-bind.
              (let ((params (first rest))
                    (store-vars (second rest))
                    (body (cddr rest))
                    (doc nil)
                    (decls '()))
                ;; Skip docstring if present
                (when (and (stringp (car body)) (cdr body))
                  (setf doc (car body))
                  (setf body (cdr body)))
                (loop while (and (consp (car body))
                                 (eq (caar body) 'declare))
                      do (push (pop body) decls))
                ;; The defsetf lambda list is an ordinary lambda list (CLHS 3.4.7):
                ;; &optional with defaults, &rest and &key all occur (McCLIM's
                ;; DEFMETHOD* expands to (defsetf f (p &optional r &key k) ...)).
                ;; BODY-FN takes the store variables and then that lambda list, so
                ;; the parameters are parsed by LAMBDA itself. The expander binds a
                ;; temporary to each argument form of the place and passes the
                ;; temporaries; a keyword in a keyword position is passed as itself
                ;; so &key can match it. A missing optional or key parameter gets
                ;; its default at expansion time. &environment is bound to NIL.
                (let* ((env-pos (position '&environment params))
                       (env-var (and env-pos (nth (1+ env-pos) params)))
                       (lambda-list (if env-pos
                                        (append (subseq params 0 env-pos)
                                                (nthcdr (+ env-pos 2) params))
                                        params))
                       (n-positional (or (position-if (lambda (p) (member p '(&rest &key &allow-other-keys)))
                                                      lambda-list)
                                         (length lambda-list)))
                       (n-positional (- n-positional (if (member '&optional (subseq lambda-list 0 n-positional)) 1 0)))
                       (has-key (and (member '&key lambda-list) t)))
                  `(progn
                     (eval-when (:compile-toplevel :load-toplevel :execute)
                       (setf (gethash ,(%setf-key accessor) *setf-expanders*)
                             (let ((body-fn (lambda (,@store-vars ,@lambda-list)
                                              ,@(reverse decls)
                                              (let (,@(when env-var `((,env-var nil))))
                                                ,@(when env-var `((declare (ignorable ,env-var))))
                                                (block ,accessor ,@body)))))
                               (lambda (place value)
                                 (let ((bindings '())
                                       (call-args '())
                                       (store-gensyms
                                         (mapcar (lambda (sv) (gensym (string sv))) ',store-vars)))
                                   (loop for arg in (cdr place)
                                         for i from 0
                                         do (if (and ,has-key (>= i ,n-positional)
                                                     (evenp (- i ,n-positional)) (keywordp arg))
                                                (push arg call-args)
                                                (let ((g (gensym "ARG")))
                                                  (push (list g arg) bindings)
                                                  (push g call-args))))
                                   (let ((body-form (apply body-fn (append store-gensyms
                                                                           (nreverse call-args))))
                                         (bindings (nreverse bindings)))
                                     (if (= (length store-gensyms) 1)
                                         (list* 'let*
                                                (append bindings
                                                        (list (list (car store-gensyms) value)))
                                                (list body-form))
                                         (list* 'let* bindings
                                                (list (list* 'multiple-value-bind
                                                             store-gensyms value
                                                             (list body-form)))))))))))
                     ;; Record how many store variables this place has, so
                     ;; GET-SETF-EXPANSION returns the right count (not always 1).
                     (eval-when (:compile-toplevel :load-toplevel :execute)
                       (setf (gethash ,(%setf-key accessor) *setf-expander-store-counts*)
                             ,(length store-vars)))
                     ,@(when doc
                         `((funcall #'(setf documentation) ,doc ',accessor 'setf)))
                     ',accessor)))))))

;;; --- define-setf-expander ---
;;; (define-setf-expander access-fn lambda-list body...)
;;; Defines a custom get-setf-expansion for access-fn.
;;; Body returns 5 values: (temps vals stores setter getter).
;;; Body is within implicit block named access-fn.
;;; Lambda-list may include &whole var (bound to the full place form).
(setf (gethash 'define-setf-expander *macros*)
      (lambda (form)
        (let* ((accessor (cadr form))
               (lambda-list (caddr form))
               (body (%doc-first (cdddr form)))
               ;; Strip &whole from lambda-list: (&whole var ...) binds var to the place form
               (whole-pos (member '&whole lambda-list))
               (whole-var (if whole-pos (cadr whole-pos) nil))
               ;; Lambda-list without &whole and its variable name
               (no-whole-ll (if whole-pos
                                (append (ldiff lambda-list whole-pos) (cddr whole-pos))
                                lambda-list))
               ;; Strip &environment from lambda-list
               (env-pos (member '&environment no-whole-ll))
               (env-var (if env-pos (cadr env-pos) (gensym "ENV")))
               ;; Lambda-list without &environment varname
               (clean-ll (if env-pos
                             (append (ldiff no-whole-ll env-pos) (cddr env-pos))
                             no-whole-ll))
               ;; Detect and strip leading docstring
               (docstring (and (consp body) (stringp (car body)) (cdr body) (car body)))
               (decls (nth-value 0 (extract-declarations (if docstring (cdr body) body))))
               (real-body (nth-value 1 (extract-declarations (if docstring (cdr body) body)))))
          (if whole-var
              ;; With &whole: expander-fn takes (place-form env) and binds whole-var to place
              `(progn
                 (eval-when (:compile-toplevel :load-toplevel :execute)
                   (setf (gethash ,(%setf-key accessor) *setf-expansion-fns*)
                         (let ((expander-fn
                                (lambda (,env-var ,whole-var ,@clean-ll)
                                  (declare (ignorable ,env-var))
                                  ,@decls
                                  (block ,accessor ,@real-body))))
                           (lambda (place)
                             (apply expander-fn (%setf-expander-env) place (cdr place))))))
                 ,@(when docstring
                     `((funcall #'(setf documentation) ,docstring ',accessor 'setf)))
                 ',accessor)
              ;; Without &whole: expander-fn takes (env arg1 arg2...) for args from (cdr place)
              `(progn
                 (eval-when (:compile-toplevel :load-toplevel :execute)
                   (setf (gethash ,(%setf-key accessor) *setf-expansion-fns*)
                         (let ((expander-fn
                                (lambda (,env-var ,@clean-ll)
                                  (declare (ignorable ,env-var))
                                  ,@decls
                                  (block ,accessor ,@real-body))))
                           (lambda (place)
                             (apply expander-fn (%setf-expander-env) (cdr place))))))
                 ,@(when docstring
                     `((funcall #'(setf documentation) ,docstring ',accessor 'setf)))
                 ',accessor)))))

;;; --- %get-setf-expansion: helper for read-modify-write macros ---
;;; Returns (temps vals stores setter getter) for a place.
;;; Ensures each subform of the place is evaluated exactly once.
(defun %place-arity-problem (place)
  "A message when PLACE, a call of a standard accessor, has the wrong number of arguments, else NIL."
  (let* ((name (and (consp place) (car place)))
         (n (and (symbolp name) (%proper-list-p place) (length (cdr place))))
         (range (and n
                     (cdr (assoc name '((car 1 . 1) (cdr 1 . 1) (caar 1 . 1) (cadr 1 . 1) (cdar 1 . 1) (cddr 1 . 1)
                                        (first 1 . 1) (second 1 . 1) (third 1 . 1) (fourth 1 . 1) (fifth 1 . 1)
                                        (rest 1 . 1) (symbol-value 1 . 1) (symbol-function 1 . 1) (symbol-plist 1 . 1)
                                        (fdefinition 1 . 1) (macro-function 1 . 2) (get 2 . 3) (gethash 2 . 3)
                                        (nth 2 . 2) (elt 2 . 2) (svref 2 . 2) (char 2 . 2) (schar 2 . 2)
                                        (aref 1 . nil) (bit 1 . nil) (sbit 1 . nil) (ldb 2 . 2) (mask-field 2 . 2)
                                        (getf 2 . 3) (subseq 2 . 3) (fill-pointer 1 . 1) (documentation 2 . 2)))))))
    (cond ((and (consp place) (consp (car place)))
           (let ((*print-pretty* nil) (*print-length* 6) (*print-level* 3))
             (format nil "~S is not a valid place: illegal function call" place)))
          ((and range
                (or (< n (car range)) (and (cdr range) (> n (cdr range)))))
           (let ((*print-pretty* nil) (*print-length* 6) (*print-level* 3))
             (format nil "~S is not a valid place: wrong number of arguments" place))))))

(defun %check-place-arity (place)
  "Signal a PROGRAM-ERROR when PLACE, a call of a standard accessor, has the wrong number of arguments."
  (let ((p (%place-arity-problem place)))
    (when p (error 'program-error :format-control "~A" :format-arguments (list p)))))

(defun %get-setf-expansion (place)
  (cond
    ((symbolp place)
     ;; Check for symbol-macro first
     (let ((sm-exp (lookup-symbol-macro place)))
       (if sm-exp
           (%get-setf-expansion sm-exp)
           (let ((s (gensym "STORE")))
             (values nil nil (list s) `(setq ,place ,s) place)))))
    ((consp place)
     (%check-place-arity place)
     (case (car place)
       (values
        ;; (values p1 p2 ...): multiple-store expansion
        ;; Each sub-place gets its own store variable
        (let* ((sub-places (cdr place))
               (sub-expansions (mapcar (lambda (p) (multiple-value-list (%get-setf-expansion p)))
                                       sub-places))
               (all-temps (apply #'append (mapcar #'first sub-expansions)))
               (all-vals  (apply #'append (mapcar #'second sub-expansions)))
               (all-stores (apply #'append (mapcar #'third sub-expansions)))
               (setter `(progn ,@(mapcar #'fourth sub-expansions)))
               (getter `(values ,@(mapcar #'fifth sub-expansions))))
          (values all-temps all-vals all-stores setter getter)))
       (car
        (let ((obj (gensym "OBJ")) (s (gensym "STORE")))
          (values (list obj) (list (cadr place)) (list s)
                  ;; Storing-form must return store value per CLHS 5.1.2;
                  ;; rplaca returns the cons, so wrap with progn.
                  `(progn (rplaca ,obj ,s) ,s)
                  `(car ,obj))))
       (cdr
        (let ((obj (gensym "OBJ")) (s (gensym "STORE")))
          (values (list obj) (list (cadr place)) (list s)
                  `(progn (rplacd ,obj ,s) ,s)
                  `(cdr ,obj))))
       ((aref sbit bit)
        ;; Multi-index support for aref/sbit/bit (rank-0 arrays have no indices)
        (let* ((arr (gensym "ARR"))
               (indices (cddr place))
               (idx-temps (mapcar (lambda (x) (declare (ignore x)) (gensym "IDX")) indices))
               (s (gensym "STORE")))
          (values (cons arr idx-temps)
                  (cons (if (eq (car place) 'sbit) `(%check-sbit ,(cadr place)) (cadr place)) indices)
                  (list s)
                  `(%aref-set ,arr ,@idx-temps ,s)
                  `(,(car place) ,arr ,@idx-temps))))
       (svref
        (let ((arr (gensym "ARR")) (idx (gensym "IDX")) (s (gensym "STORE")))
          (values (list arr idx) (list (cadr place) (caddr place)) (list s)
                  `(%aref-set ,arr ,idx ,s)
                  `(svref ,arr ,idx))))
       (elt
        (let ((arr (gensym "ARR")) (idx (gensym "IDX")) (s (gensym "STORE")))
          (values (list arr idx) (list (cadr place) (caddr place)) (list s)
                  `(%set-elt ,arr ,idx ,s)
                  `(elt ,arr ,idx))))
       (nth
        (let ((n (gensym "N")) (lst (gensym "LST")) (s (gensym "STORE")))
          (values (list n lst) (list (cadr place) (caddr place)) (list s)
                  `(progn (rplaca (nthcdr ,n ,lst) ,s) ,s)
                  `(nth ,n ,lst))))
       (cadr
        (let ((obj (gensym "OBJ")) (s (gensym "STORE")))
          (values (list obj) (list (cadr place)) (list s)
                  `(progn (rplaca (cdr ,obj) ,s) ,s)
                  `(cadr ,obj))))
       (cdar
        (let ((obj (gensym "OBJ")) (s (gensym "STORE")))
          (values (list obj) (list (cadr place)) (list s)
                  `(progn (rplacd (car ,obj) ,s) ,s)
                  `(cdar ,obj))))
       ;; gethash/get/char/slot-value/symbol-value have explicit setters (matching
       ;; the SETF macro's cond cases). Without these they fell to the generic
       ;; fallback, whose store form re-emitted (setf place store): which the SETF
       ;; macro re-expands correctly, but get-setf-expansion would then RETURN
       ;; (setf (gethash..) s) rather than the proper accessor store form, and the
       ;; fallback's funcall-ization (below) would mis-treat them as (setf gethash)
       ;; function places. Modeling them here keeps incf/push/get-setf-expansion and
       ;; the funcall fallback all correct.
       (gethash
        (let ((k (gensym "KEY")) (h (gensym "TABLE")) (s (gensym "STORE"))
              (default (cadddr place)))
          (if default
              (let ((d (gensym "DEF")))
                (values (list k h d) (list (cadr place) (caddr place) default) (list s)
                        `(puthash ,k ,h ,s)
                        `(gethash ,k ,h ,d)))
              (values (list k h) (list (cadr place) (caddr place)) (list s)
                      `(puthash ,k ,h ,s)
                      `(gethash ,k ,h)))))
       (get
        (let ((sym (gensym "SYM")) (ind (gensym "IND")) (s (gensym "STORE"))
              (default (cadddr place)))
          (if default
              (let ((d (gensym "DEF")))
                (values (list sym ind d) (list (cadr place) (caddr place) default) (list s)
                        `(put-prop ,sym ,ind ,s)
                        `(get ,sym ,ind ,d)))
              (values (list sym ind) (list (cadr place) (caddr place)) (list s)
                      `(put-prop ,sym ,ind ,s)
                      `(get ,sym ,ind)))))
       (char
        (let ((str (gensym "STR")) (idx (gensym "IDX")) (s (gensym "STORE")))
          (values (list str idx) (list (cadr place) (caddr place)) (list s)
                  `(%char-set ,str ,idx ,s)
                  `(char ,str ,idx))))
       (slot-value
        (let ((obj (gensym "OBJ")) (name (gensym "NAME")) (s (gensym "STORE")))
          (values (list obj name) (list (cadr place) (caddr place)) (list s)
                  `(%set-slot-value ,obj ,name ,s)
                  `(slot-value ,obj ,name))))
       (symbol-value
        (let ((sym (gensym "SYM")) (s (gensym "STORE")))
          (values (list sym) (list (cadr place)) (list s)
                  `(%set-symbol-value ,sym ,s)
                  `(symbol-value ,sym))))
       (the
        ;; (the type place): type is not a form; recurse on actual place
        (%get-setf-expansion (caddr place)))
       (t
        ;; Check for define-setf-expander first (5-value protocol), package-aware
        (let ((dse-fn (and (symbolp (car place))
                           (%lookup-setf-expander (car place) *setf-expansion-fns*))))
          (if dse-fn
              (funcall dse-fn place)
              ;; Check for defsetf expander (2-arg: place value -> form)
              (let ((exp-fn (and (symbolp (car place))
                                 (%lookup-setf-expander (car place) *setf-expanders*))))
                (if exp-fn
                    ;; Build proper 5-value expansion: evaluate each place arg exactly once.
                    ;; A defsetf long form may declare several store variables; report
                    ;; that many (CLHS: one store var per stored value). The expander
                    ;; takes a single VALUE form and binds it via multiple-value-bind,
                    ;; so we feed it (values s1 ... sN) over our N store gensyms.
                    (let* ((args (cdr place))
                           (temps (mapcar (lambda (x) (declare (ignore x)) (gensym "TEMP")) args))
                           (n-stores (or (%lookup-setf-expander (car place)
                                                                *setf-expander-store-counts*)
                                         1))
                           (stores (loop repeat (max 1 n-stores) collect (gensym "STORE")))
                           (temp-place (cons (car place) temps))
                           (value-form (if (= (length stores) 1)
                                           (car stores)
                                           (cons 'values stores))))
                      (values temps args stores
                              (funcall exp-fn temp-place value-form)
                              temp-place))
                    ;; Try macroexpanding the place before falling back
                    (let ((expander (and (symbolp (car place))
                                         (find-macro-expander (car place)))))
                      (if expander
                          (%get-setf-expansion (funcall expander place))
                          ;; Fallback. CLHS 5.1.2.5: a function-call place (f a1..aN)
                          ;; has store form (funcall #'(setf f) store t1..tN) with the
                          ;; args evaluated once via temps, and getter (f t1..tN).
                          ;; (GET-SETF-EXPANSION.1 requires #'(setf f) here, not a
                          ;; re-emitted (setf place store).) APPLY and any non-symbol
                          ;; operator are modeled only by the SETF macro, not as
                          ;; (setf op) functions, so for those we defer by re-emitting
                          ;; (setf place store) for the macro to expand.
                          (if (and (symbolp (car place)) (not (eq (car place) 'apply)))
                              (let* ((args (cdr place))
                                     (temps (mapcar (lambda (a) (declare (ignore a))
                                                      (gensym "TEMP")) args))
                                     (s (gensym "STORE")))
                                (values temps args (list s)
                                        `(funcall #'(setf ,(car place)) ,s ,@temps)
                                        `(,(car place) ,@temps)))
                              (let ((s (gensym "STORE")))
                                (values nil nil (list s) `(setf ,place ,s) place))))))))))))
    (t (error 'program-error :format-control "GET-SETF-EXPANSION: ~S is not a place" :format-arguments (list place)))))

;;; Get-setf-expansion of a CCASE / CTYPECASE keyplace, or a read-once literal.
(defun %get-keyplace-expansion (keyform)
  (if (or (symbolp keyform) (consp keyform))
      (%get-setf-expansion keyform)
      (values nil nil nil nil keyform)))

;;; --- %dmm-helper: runtime helper for define-modify-macro generated macros ---
;;; Expands (name place extra-args) to a proper read-modify-write form.
;;; fn is the function symbol (e.g. '+), extra-args is a list of additional arg forms.
(defun %dmm-helper (place fn extra-args)
  (multiple-value-bind (temps vals stores setter getter)
      (%get-setf-expansion place)
    (let ((store (car stores))
          (computation (list* fn getter extra-args)))
      `(let* ,(mapcar #'list temps vals)
         (let ((,store ,computation))
           ,setter
           ;; The value is the new value, not whatever the storing form returns (the
           ;; storing form of GETF returns the plist).
           ,store)))))

;;; --- push ---
(defun %check-macro-arity (form min max)
  "Signal a PROGRAM-ERROR when the macro FORM has fewer than MIN or more than MAX arguments."
  (let ((n (if (listp (cdr form)) (length (cdr form)) 0)))
    (when (or (< n min) (> n max))
      (error 'program-error
             :format-control "~S: wrong number of arguments: ~D (expected ~D~A)"
             :format-arguments (list (car form) n min
                                     (cond ((= min max) "") (t (format nil " to ~D" max))))))))

(setf (gethash 'push *macros*)
      (lambda (form)
        (%check-macro-arity form 2 2)
        (let ((item (cadr form))
              (place (caddr form)))
          (multiple-value-bind (temps vals stores setter getter)
              (%get-setf-expansion place)
            (let ((item-var (gensym "ITEM")))
              `(let* ((,item-var ,item)
                      ,@(mapcar #'list temps vals))
                 (let ((,(car stores) (cons ,item-var ,getter)))
                   ,setter
                   ,(car stores))))))))

;;; --- pushnew ---
(setf (gethash 'pushnew *macros*)
      (lambda (form)
        ;; (pushnew item place &key test test-not key)
        (let ((item (cadr form))
              (place (caddr form))
              (keys (cdddr form)))
          (multiple-value-bind (temps vals stores setter getter)
              (%get-setf-expansion place)
            (let ((item-var (gensym "ITEM")))
              `(let* ((,item-var ,item)
                      ,@(mapcar #'list temps vals))
                 (let ((,(car stores) (adjoin ,item-var ,getter ,@keys)))
                   ,setter
                   ,(car stores))))))))

;;; --- remf ---
(setf (gethash 'remf *macros*)
      (lambda (form)
        ;; (remf place indicator) -> remove first pair with indicator from plist
        (let ((place (cadr form))
              (indicator (caddr form)))
          (multiple-value-bind (temps vals stores setter getter)
              (%get-setf-expansion place)
            (let ((ind-var (gensym "IND"))
                  (plist-var (gensym "PLIST")))
              `(let* (,@(mapcar #'list temps vals)
                      (,ind-var ,indicator)
                      (,plist-var ,getter))
                 (cond
                   ((null ,plist-var) nil)
                   ((eq (car ,plist-var) ,ind-var)
                    (let ((,(car stores) (cddr ,plist-var)))
                      ,setter)
                    t)
                   (t
                    (do ((tail ,plist-var (cddr tail)))
                        ((null (cddr tail)) nil)
                      (when (eq (caddr tail) ,ind-var)
                        (rplacd (cdr tail) (cddddr tail))
                        (return t)))))))))))

;;; --- pop ---
(setf (gethash 'pop *macros*)
      (lambda (form)
        (%check-macro-arity form 1 1)
        (let ((place (cadr form)))
          (multiple-value-bind (temps vals stores setter getter)
              (%get-setf-expansion place)
            (let ((result-var (gensym "RESULT")))
              `(let* (,@(mapcar #'list temps vals))
                 (let* ((,result-var (car ,getter))
                        (,(car stores) (cdr ,getter)))
                   ,setter
                   ,result-var)))))))

;;; The store variables of each place, bound to its old values once, left to right.
;;; A place that has one store variable and a getter the compiler knows to be a double-float,
;;; single-float or fixnum binds it in a LET with that declaration, so the old value stays a native
;;; slot (a swap of two elements of a float array allocated a DoubleFloat per element).
(defun %bind-place-value (vars form body)
  (if (and (consp vars) (null (cdr vars)))
      (let ((decl (%typed-delta-declaration form (car vars))))
        `(let ((,(car vars) ,form)) ,@decl ,body))
      `(multiple-value-bind ,vars ,form ,body)))

(defun %save-place-values (expansions save-lists body)
  (if (null expansions)
      body
      (%bind-place-value (car save-lists) (fifth (car expansions))
                         (%save-place-values (cdr expansions) (cdr save-lists) body))))

(defun %bind-store-vars (stores saves body)
  "BODY with the store variables STORES bound to the saved old values SAVES: a LET for one
   variable (its type then follows the saved variable), else MULTIPLE-VALUE-BIND."
  (if (and (consp stores) (null (cdr stores)) (consp saves) (null (cdr saves)))
      `(let ((,(car stores) ,(car saves))) ,body)
      `(multiple-value-bind ,stores (values ,@saves) ,body)))

(defun %fixnum-index-place (p)
  "P, with each computed index of an AREF place wrapped in (THE FIXNUM ...): an index is a
   fixnum or the access is an error anyway, and the temporary the expansion binds for it then
   stays a native integer ((rotatef (aref v i) (aref v (- n i 1))) boxed the index per swap)."
  (if (and (consp p) (eq (car p) 'aref) (consp (cdr p)) (consp (cddr p)))
      `(aref ,(cadr p)
             ,@(mapcar (lambda (i) (if (and (consp i) (not (eq (car i) 'quote))) `(the fixnum ,i) i))
                       (cddr p)))
      p))

(defun %place-temp-declarations (bindings)
  "One DECLARE for the temporaries of a place's setf expansion whose value form is statically a
   fixnum, double-float or single-float ((aref v (- n i 1)): the index is not boxed per use)."
  (let ((fix '()) (dbl '()) (sgl '()))
    (dolist (b bindings)
      (when (and (consp b) (symbolp (car b)) (consp (cdr b)) (consp (cadr b)))
        (let ((d (%typed-delta-declaration (cadr b) (car b))))
          (when d
            (let ((ty (second (second (car d)))))
              (case ty (fixnum (push (car b) fix)) (double-float (push (car b) dbl)) (single-float (push (car b) sgl))))))))
    (let ((decls '()))
      (when fix (push `(type fixnum ,@(nreverse fix)) decls))
      (when dbl (push `(type double-float ,@(nreverse dbl)) decls))
      (when sgl (push `(type single-float ,@(nreverse sgl)) decls))
      (and decls `((declare ,@decls))))))

(defun %place-store-vars (exp)
  (mapcar (lambda (s) (declare (ignore s)) (gensym "OLD")) (third exp)))

;;; --- rotatef ---
;;; (rotatef p1 p2 ... pN): cyclically rotates values through N places.
;;; p1 gets old p2, p2 gets old p3, ..., pN gets old p1. Returns nil.
(setf (gethash 'rotatef *macros*)
      (lambda (form)
        (let ((places (cdr form)))
          (if (null places)
              'nil
              (let* ((expansions
                      (mapcar (lambda (p)
                                (multiple-value-list (%get-setf-expansion (%fixnum-index-place p))))
                              places))
                     (all-bindings
                      (apply #'append
                             (mapcar (lambda (exp)
                                       (mapcar #'list (first exp) (second exp)))
                                     expansions)))
                     (save-lists (mapcar #'%place-store-vars expansions))
                     ;; rotate: place[i] <- old values of place[i+1 mod N]
                     (rotated (append (cdr save-lists) (list (car save-lists)))))
                `(let* (,@all-bindings)
                   ,@(%place-temp-declarations all-bindings)
                   ,(%save-place-values
                     expansions save-lists
                     `(progn
                        ,@(mapcar (lambda (exp saves)
                                    (%bind-store-vars (third exp) saves (fourth exp)))
                                  expansions rotated)
                        nil))))))))

;;; --- shiftf ---
;;; (shiftf p1 p2 ... pN newval)
;;; Shifts values: p1<-old(p2), p2<-old(p3), ..., pN<-newval.
;;; Returns old value of p1 (single value).
(setf (gethash 'shiftf *macros*)
      (lambda (form)
        (%check-macro-arity form 2 most-positive-fixnum)
        (let* ((args (cdr form))
               (places (butlast args))
               (newval (car (last args))))
          (cond
            ((null places) nil)
            ;; One variable: (PROG1 P (SETQ P NEW)). The new value stays in the SETQ, where the typed
            ;; paths see it ((shiftf i (1+ i)) is a counter step). With more places the new value has
            ;; to be computed before the first store: (shiftf a b (+ a b)) reads the old A.
            ((and (null (cdr places))
                  (let ((p (car places)))
                    (and (symbolp p) p (not (eq p t)) (not (keywordp p))
                         (not (nth-value 1 (lookup-symbol-macro p))))))
             `(prog1 ,(car places) (setq ,(car places) ,newval)))
            (t
              (let* ((expansions
                      (mapcar (lambda (p)
                                (multiple-value-list (%get-setf-expansion (%fixnum-index-place p))))
                              places))
                     (all-bindings
                      (apply #'append
                             (mapcar (lambda (exp)
                                       (mapcar #'list (first exp) (second exp)))
                                     expansions)))
                     (save-lists (mapcar #'%place-store-vars expansions))
                     (new-saves (%place-store-vars (car (last expansions))))
                     ;; Each place gets the old values of the next; last gets newval.
                     (shifted (append (cdr save-lists) (list new-saves))))
                `(let* (,@all-bindings)
                   ,@(%place-temp-declarations all-bindings)
                   ,(%save-place-values
                     expansions save-lists
                     `(multiple-value-bind ,new-saves ,newval
                        (progn
                          ,@(mapcar (lambda (exp saves)
                                      (%bind-store-vars (third exp) saves (fourth exp)))
                                    expansions shifted)
                          ,(car (car save-lists))))))))))))

;;; The temporary that holds INCF's / DECF's delta (kept so the delta is
;;; evaluated after the place's subforms and before the place is read) was an
;;; undeclared binding, so the typed paths could not see the type of the delta
;;; through it: (incf acc (aref v i)) on a FIXNUM or DOUBLE-FLOAT ACC boxed the
;;; delta and added generically, 24 B a step, where (setq acc (+ acc (aref v
;;; i))) was 0 B. When the delta is statically a fixnum, a double-float or a
;;; single-float, the temporary is declared so. The answer depends on the
;;; declarations in scope, so such an expansion is not reused elsewhere (as
;;; DOTIMES does for its limit).
(defun %typed-delta-declaration (delta tmp)
  "A list of the DECLARE for TMP, bound to the INCF / DECF delta form DELTA,
   when DELTA is statically of a type the typed paths keep unboxed; else NIL."
  (if (or (numberp delta) (not (and (boundp '*cstate*) *cstate*)))
      nil
      (let ((ty (cond ((let ((*fixnum-wrap-licensed* nil)) (fixnum-typed-p delta))
                       'fixnum)
                      ((double-float-typed-p delta) 'double-float)
                      ((single-float-typed-p delta) 'single-float))))
        (setf *expansion-unreusable* t)
        (and ty `((declare (type ,ty ,tmp)))))))

;;; A literal number delta needs no temporary: evaluating it has no effect, so
;;; reading it after the place is the same as before. Kept in the arithmetic, a
;;; constant gives the range proof of (+ I 1) a bound to work with, where the
;;; temporary was a boxed slot read back for every step.
;;;
;;; A variable place is updated by a SETQ of the sum itself, not through the
;;; store temporary of its setf expansion: the SETQ of a variable whose slot
;;; holds a raw int64 (a declared parameter or LET binding) lowers the sum it
;;; is given natively, but a store temporary in between is a boxed binding, so
;;; the sum went through the generic promoting add and was unboxed again.
(defun %struct-incf-match (setter stores)
  "For the setter of a structure accessor whose slot is declared FIXNUM,
   (PROGN (%CHECK-SLOT-TYPE S 'FIXNUM 'STRUCT 'SLOT) (%STRUCT-SET OBJ IDX S 'TYPE)) with S the one
   store variable: (OBJ IDX TYPE (STRUCT . SLOT)); else NIL."
  (and (consp setter) (eq (car setter) 'progn) (= (length setter) 3)
       (null (cdr stores))
       (let ((chk (second setter)) (set (third setter)) (v (car stores)))
         (and (consp chk) (eq (car chk) '%check-slot-type) (= (length chk) 5)
              (eq (second chk) v)
              (equal (third chk) '(quote fixnum))
              (consp (fourth chk)) (eq (car (fourth chk)) 'quote)
              (consp (fifth chk)) (eq (car (fifth chk)) 'quote)
              (consp set) (eq (car set) '%struct-set) (= (length set) 5)
              (integerp (third set))
              (eq (fourth set) v)
              (consp (fifth set)) (eq (car (fifth set)) 'quote)
              (list (second set) (third set) (cadr (fifth set))
                    (cons (cadr (fourth chk)) (cadr (fifth chk))))))))

;;; INCF / DECF of an AREF whose array and index forms are plain variables (or numbers):
;;; binding them to temporaries first makes the array an alias the compiler cannot
;;; see the element type through, so a double-float or fixnum array element read
;;; and written back ran the generic path (a 64-element gradient update: 1.2 us
;;; against 34 ns). When the delta cannot assign anything (only arithmetic on
;;; variables, numbers and array reads), reading the variables again after the
;;; delta is the same as having read them before it, so the temporaries go.
(defparameter +incf-pure-delta-heads+
  '(+ - * / 1+ 1- aref svref elt float sqrt abs min max exp log sin cos tan tanh expt
    coerce the ash logand logior logxor mod rem floor truncate ceiling round))

(defun %incf-plain-variable-p (v)
  "T when V is a variable (or number) to use as is: not a symbol macro, whose
   expansion would be evaluated again at every use."
  (or (numberp v)
      (and (symbolp v) v (not (keywordp v)) (not (eq v t))
           (not (nth-value 1 (lookup-symbol-macro v))))))

(defun %incf-arith-delta-p (form)
  "True when FORM is an integer arithmetic tree: numbers, variables, and + - * (two operands), 1+ and 1-.
   Evaluating it has no effect, so (INCF N FORM) can read it after N and compute N + FORM as one tree (the
   typed paths then keep the sum in an int64 where a temporary for FORM boxed it)."
  (cond ((numberp form) t)
        ((symbolp form) (and form (%incf-plain-variable-p form)))
        ((and (consp form) (symbolp (car form)) (not (local-function-entry (car form)))
              (not (macrolet-shadowed-p (car form))))
         (case (car form)
           ((+ - *) (and (= (length form) 3) (%incf-arith-delta-p (cadr form)) (%incf-arith-delta-p (caddr form))))
           ((1+ 1-) (and (= (length form) 2) (%incf-arith-delta-p (cadr form))))
           (t nil)))
        (t nil)))

(defun %incf-pure-delta-p (form)
  (cond ((atom form) (or (not (symbolp form)) (null form)
                         (not (nth-value 1 (lookup-symbol-macro form)))))
        ((eq (car form) 'quote) t)
        ((eq (car form) 'the) (and (consp (cdr form)) (consp (cddr form))
                                   (%incf-pure-delta-p (caddr form))))
        ((and (symbolp (car form)) (member (car form) +incf-pure-delta-heads+)
              (not (local-function-entry (car form))))
         (every #'%incf-pure-delta-p (cdr form)))
        (t nil)))

(defun %incf-elide-aref-temps (place temps vals setter getter delta)
  "TEMPS VALS SETTER GETTER of an AREF place with the temporaries that hold a plain
   variable or number replaced by it, when DELTA cannot assign (see above). The
   other temporaries stay, in their order."
  (if (and (consp place) (eq (car place) 'aref)
           (not (local-function-entry 'aref))
           (%incf-pure-delta-p delta))
      (let ((keep-temps '()) (keep-vals '()) (alist '()))
        (loop for tm in temps for v in vals
              do (if (%incf-plain-variable-p v)
                     (push (cons tm v) alist)
                     (progn (push tm keep-temps) (push v keep-vals))))
        (values (nreverse keep-temps) (nreverse keep-vals)
                (sublis alist setter) (sublis alist getter)))
      (values temps vals setter getter)))

(defun %ranged-int-type-p (ty)
  "True when TY is an integer type whose every value is a fixnum."
  (or (and (consp ty) (member (car ty) '(unsigned-byte signed-byte))
           (consp (cdr ty)) (integerp (cadr ty)) (null (cddr ty))
           (<= 1 (cadr ty) 62))
      (and (consp ty) (eq (car ty) 'integer) (= (length ty) 3)
           (typep (cadr ty) 'fixnum) (typep (caddr ty) 'fixnum))
      (and (consp ty) (eq (car ty) 'mod) (consp (cdr ty)) (typep (cadr ty) 'fixnum))))

(defun %ranged-slot-setter-p (setter stores)
  "True for the setter of a structure accessor whose slot is declared a bounded integer type other
   than FIXNUM: (PROGN (%CHECK-SLOT-TYPE S 'TYPE ...) (%STRUCT-SET OBJ IDX S 'STRUCT)) with S the one
   store variable."
  (and (consp setter) (eq (car setter) 'progn) (= (length setter) 3)
       (null (cdr stores))
       (let ((chk (second setter)) (set (third setter)) (v (car stores)))
         (and (consp chk) (eq (car chk) '%check-slot-type) (= (length chk) 5)
              (eq (second chk) v)
              (consp (third chk)) (eq (car (third chk)) 'quote)
              (%ranged-int-type-p (cadr (third chk)))
              (consp set) (eq (car set) '%struct-set) (= (length set) 5)
              (integerp (third set))
              (eq (fourth set) v)))))

(defun %incf-expansion (form op tmp-name)
  "The expansion of INCF (OP +) or DECF (OP -) FORM."
  (%check-macro-arity form 1 2)
  (let* ((place (cadr form))
         (delta (if (cddr form) (caddr form) 1))
         (exp (multiple-value-list (%get-setf-expansion place)))
         (temps (first exp))
         (vals  (second exp))
         (stores (third exp))
         (setter (fourth exp))
         (getter (fifth exp))
         (literal (numberp delta))
         (delta-tmp (gensym tmp-name)))
    (multiple-value-setq (temps vals setter getter)
      (%incf-elide-aref-temps place temps vals setter getter delta))
    ;; (INCF (GETHASH KEY TABLE [DEF]) DELTA): one call that finds the entry once. KEY, TABLE,
    ;; DEF and DELTA are evaluated in this order, before the table is read, as in the general
    ;; expansion below.
    (when (and (consp place) (eq (car place) 'gethash) (<= 3 (length place) 4)
               (not (local-function-entry 'gethash))
               (not (macrolet-shadowed-p 'gethash)))
      (return-from %incf-expansion
        `(,(if (eq op '+) '%gethash-incf '%gethash-decf)
          ,(second place) ,(third place) ,(if (fourth place) (fourth place) nil) ,delta)))
    ;; (INCF (AREF A I ...) DELTA) where A and the subscripts are plain variables or numbers: no
    ;; temporaries. The general expansion below binds A and I to fresh variables, which hides the
    ;; declared type of the array from the typed AREF paths: (incf (aref a i) (* (aref b i) x)) on
    ;; DOUBLE-FLOAT arrays was 30 ns an element, 40 times the SETF form, which keeps the array
    ;; variable. The old value is read before the delta here and after it in the general expansion,
    ;; so this is only for a delta that cannot store into the element: a call in it might.
    (when (and (consp place) (eq (car place) 'aref) (cdr place)
               (%incf-pure-delta-p delta)
               (not (local-function-entry 'aref))
               (not (macrolet-shadowed-p 'aref))
               (every (lambda (f) (or (numberp f)
                                      (and (symbolp f) f (not (keywordp f))
                                           (not (%symbol-macro-name-p f)))))
                      (cdr place)))
      (return-from %incf-expansion
        `(%aref-set ,@(cdr place) (,op (aref ,@(cdr place)) ,delta))))
    ;; INCF / DECF of a structure slot declared FIXNUM: one primitive reads, adds, checks that the
    ;; result is still a fixnum and stores, on the raw slot, instead of boxing the sum for a
    ;; separate check and store. The setter is the one the accessor's SETF expansion made.
    (let ((m (%struct-incf-match setter stores)))
      (when m
        ;; The object and the delta plain variables or numbers: no temporaries, so the form is the
        ;; primitive itself (a statement then calls its void entry).
        (when (and (every (function %incf-plain-variable-p) vals)
                   (%incf-plain-variable-p delta)
                   (null (cdr temps)))
          (return-from %incf-expansion
            `(,(if (eq op '+) '%struct-incf '%struct-decf)
              ,(sublis (mapcar (function cons) temps vals) (first m)) ,(second m) ,delta
              (quote ,(third m)) (quote ,(fourth m)))))
        (return-from %incf-expansion
          `(let* (,@(mapcar #'list temps vals)
                  ,@(unless literal `((,delta-tmp ,delta))))
             (,(if (eq op '+) '%struct-incf '%struct-decf)
              ,(first m) ,(second m) ,(if literal delta delta-tmp)
              (quote ,(third m)) (quote ,(fourth m)))))))
    (if (and (symbolp place) (null temps)
             (equal setter `(setq ,place ,(car stores))))
        (if (or literal (%incf-arith-delta-p delta))
            `(setq ,place (,op ,place ,delta))
            `(let ((,delta-tmp ,delta))
               ,@(%typed-delta-declaration delta delta-tmp)
               (setq ,place (,op ,place ,delta-tmp))))
        ;; The value of INCF / DECF is the new value. The storing form of GETF, LDB and
        ;; MASK-FIELD returns the whole plist / integer, so for them the store variable is
        ;; the value; for the other places the storing form is the value, as before.
        ;; A place with several store variables, (VALUES A B), is given the new
        ;; value in the first and NIL in the others.
        (let ((result (if (or (cdr stores)
                              (and (consp place) (member (car place) '(getf ldb mask-field))))
                          `(progn ,setter ,(car stores))
                          setter))
              (extra (mapcar (lambda (s) (list s nil)) (cdr stores)))
              ;; A bounded-integer slot: the sum is held as a raw int64, the overflow check of the typed
              ;; add and the slot check make the range test.
              (ranged-decl (when (%ranged-slot-setter-p setter stores)
                             `((declare (type fixnum ,(car stores)))))))
          (if literal
              `(let* (,@(mapcar #'list temps vals)
                      (,(car stores) (,op ,getter ,delta))
                      ,@extra)
                 ,@ranged-decl
                 ,result)
              `(let* (,@(mapcar #'list temps vals)
                      (,delta-tmp ,delta)
                      (,(car stores) (,op ,getter ,delta-tmp))
                      ,@extra)
                 ,@(%typed-delta-declaration delta delta-tmp)
                 ,@ranged-decl
                 ,result))))))

;;; --- incf ---
(setf (gethash 'incf *macros*)
      (lambda (form) (%incf-expansion form '+ "INCF-DELTA")))

;;; --- decf ---
(setf (gethash 'decf *macros*)
      (lambda (form) (%incf-expansion form '- "DECF-DELTA")))

;;; --- prog1 ---
(setf (gethash 'prog1 *macros*)
      (lambda (form)
        (%check-macro-arity form 1 most-positive-fixnum)
        (let ((tmp (gensym "P1")))
          `(let ((,tmp ,(cadr form)))
             ,@(cddr form)
             ,tmp))))

;;; --- prog2 ---
(setf (gethash 'prog2 *macros*)
      (lambda (form)
        (%check-macro-arity form 2 most-positive-fixnum)
        (let ((tmp (gensym "P2")))
          `(progn
             ,(cadr form)
             (let ((,tmp ,(caddr form)))
               ,@(cdddr form)
               ,tmp)))))

;;; --- return ---
(setf (gethash 'return *macros*)
      (lambda (form)
        `(return-from nil ,(cadr form))))

;;; --- extract-declarations ---
;;; Returns two values: list of (declare ...) forms, and remaining body.
(defun extract-declarations (body)
  (let ((decls nil)
        (rest body))
    (loop
      (if (and rest (consp (car rest)) (eq (caar rest) 'declare))
          (progn (push (car rest) decls)
                 (setq rest (cdr rest)))
          (return (values (nreverse decls) rest))))))

;;; Declaration identifiers that name something other than a type. Everything
;;; else at the head of a declaration specifier is a type specifier applying to
;;; the variables after it (CLHS 3.3.4: the abbreviated (TYPE var...) form).
(defparameter +non-type-declaration-ids+
  '(special ignore ignorable dynamic-extent inline notinline optimize ftype
    type declaration values dynamic-extent))

(defun %step-temp-type-decls (decls var temp)
  "The type declarations DECLS makes about VAR, restated for TEMP.

   A DO step temporary holds exactly the value that is about to be assigned to
   VAR, so VAR's declared type is as true of the temporary as the user's own
   declaration is of VAR -- if the step form can leave that type, the assignment
   to VAR violates the declaration either way. Without this the temporary is an
   undeclared binding, and a (DECLARE (FIXNUM I S)) loop pays a box, a generic
   operation and an unbox per step while the same loop written with DOTIMES does
   not. SPECIAL and the other non-type declaration identifiers are not carried
   over: they describe the binding, not the value."
  (let ((out '()))
    (dolist (d decls (nreverse out))
      (dolist (spec (cdr d))
        (when (consp spec)
          (multiple-value-bind (type vars)
              (if (eq (car spec) 'type)
                  (values (cadr spec) (cddr spec))
                  (values (car spec) (cdr spec)))
            (when (and type
                       (not (and (symbolp type)
                                 (member type +non-type-declaration-ids+)))
                       (member var vars :test #'eq))
              (push (list 'type type temp) out))))))))

;;; --- %simd-store ---
;;; The SETF of a DOTCL-SIMD array reader, (%SIMD-STORE NAME ARRAY INDEX... VALUE).
;;; The compiler stores a raw Vector128 when it can (COMPILE-SIMD-STORE-FORM);
;;; otherwise it is the ordinary (SETF NAME) call.
(setf (gethash '%simd-store *macros*) (lambda (form) (%simd-store-expansion form)))

(dolist (k '("F64.2" "F32.4" "S64.2" "U64.2" "S32.4" "U32.4" "S16.8" "U16.8" "S8.16" "U8.16"))
  (setf (gethash (concatenate 'string "DOTCL-SIMD:" k "-AREF") *setf-expanders*)
        (lambda (place value)
          `(%simd-store ,(car place) ,@(cdr place) ,value))))

;;; --- %induction-next ---
;;; The step of a counting loop's variable, (%INDUCTION-NEXT VAR DELTA [EXIT]):
;;; VAR plus DELTA, where DELTA is an integer, a variable V, or (- V). It is an
;;; ordinary addition; the name is what lets the compiler tell the macro's own
;;; step from any other assignment of VAR when it checks an %INDUCTION
;;; declaration (see %INDUCTION-RANGE). EXIT, when present, is the form that
;;; leaves the loop: where the compiler has given VAR an int64 slot whose last
;;; step may leave int64, it evaluates EXIT instead of storing a sum that has
;;; passed every limit the end test can compare with.
(setf (gethash '%induction-next *macros*)
      (lambda (form)
        (let ((var (cadr form)) (delta (caddr form)))
          (cond ((eql delta 1) `(1+ ,var))
                ((eql delta -1) `(1- ,var))
                ((and (consp delta) (eq (car delta) '-)) `(- ,var ,(cadr delta)))
                (t `(+ ,var ,delta))))))

(defun %induction-delta-var-p (x var others)
  (and x (symbolp x) (not (eq x t)) (not (keywordp x))
       (not (eq x var)) (not (member x others :test #'eq))))

(defun %do-induction (var step end-test &optional exit others)
  "The (%INDUCTION ...) declaration and step form for a DO variable VAR stepped
   by STEP and ended by END-TEST, as two values, or NIL when the shape is not a
   counting one: STEP adds or subtracts a positive integer literal to VAR, and
   END-TEST compares VAR against an integer literal or a variable in the
   direction that ends the loop ((>= VAR L) or (> VAR L) going up, (<= VAR L) or
   (< VAR L) going down), or is (= VAR L) (:UNTIL-EQUAL: the compiler accepts it
   only when VAR provably reaches L), or is an OR with such a comparison among
   its clauses. DO tests before every step, which is what
   the declaration claims. A step wrapped in THE keeps its THE.
   STEP may also add or subtract a variable V that is none of OTHERS (the DO's
   variables); the declaration then names V, or (- V), and the direction of the
   test (:UP or :DOWN), and the compiler checks V's sign. EXIT is the step's
   exit form (see %INDUCTION-NEXT)."
  (let* ((the-type (and (consp step) (eq (car step) 'the)
                        (consp (cdr step)) (consp (cddr step)) (null (cdddr step))
                        (cadr step)))
         (step (if the-type (caddr step) step))
         (delta (and (consp step)
                    (cond ((and (eq (car step) '1+) (eq (cadr step) var) (null (cddr step))) 1)
                          ((and (eq (car step) '1-) (eq (cadr step) var) (null (cddr step))) -1)
                          ((and (member (car step) '(+ -)) (= (length step) 3)
                                (eq (cadr step) var)
                                (integerp (caddr step)) (plusp (caddr step)))
                           (if (eq (car step) '+) (caddr step) (- (caddr step))))
                          ((and (eq (car step) '+) (= (length step) 3)
                                (eq (caddr step) var)
                                (integerp (cadr step)) (plusp (cadr step)))
                           (cadr step))
                          ((and (member (car step) '(+ -)) (= (length step) 3)
                                (eq (cadr step) var)
                                (%induction-delta-var-p (caddr step) var others))
                           (if (eq (car step) '+) (caddr step) `(- ,(caddr step))))
                          ((and (eq (car step) '+) (= (length step) 3)
                                (eq (caddr step) var)
                                (%induction-delta-var-p (cadr step) var others))
                           (cadr step)))))
         (var-delta (and delta (not (integerp delta))))
         (end-test (flet ((counting-test-p (c)
                            (and (consp c) (= (length c) 3)
                                 (eq (cadr c) var)
                                 (let ((l (caddr c)))
                                   (or (integerp l)
                                       (and l (symbolp l) (not (eq l t)) (not (keywordp l))
                                            (not (eq l var)))))
                                 (cond (var-delta (member (car c) '(>= > <= <)))
                                       ((eq (car c) '=) t)
                                       ((plusp delta) (member (car c) '(>= >)))
                                       (t (member (car c) '(<= <)))))))
                     (cond ((not delta) nil)
                           ((counting-test-p end-test) end-test)
                           ;; (OR ... (> VAR L) ...) ends the loop at the latest
                           ;; where the comparison alone would.
                           ((and (consp end-test) (eq (car end-test) 'or))
                            (find-if #'counting-test-p (cdr end-test)))))))
    (when end-test
      (let ((next (if exit
                      `(%induction-next ,var ,delta ,exit)
                      `(%induction-next ,var ,delta))))
        (values `(%induction ,var ,delta ,(caddr end-test)
                             ,(if (member (car end-test) '(> <)) t nil)
                             ,@(when (eq (car end-test) '=) '(:until-equal))
                             ,@(when var-delta
                                 (if (member (car end-test) '(> >=)) '(:up) '(:down))))
                (if the-type `(the ,the-type ,next) next))))))

(defun %do-companion-step (var step)
  "For a DO variable VAR stepped by STEP alongside a counting variable: the
   (%INDUCTION-COMPANION VAR DELTA) declaration part and the marked step, as
   two values, when STEP adds or subtracts an integer literal to VAR; else NIL."
  (let ((delta (and (consp step)
                    (cond ((and (eq (car step) '1+) (eq (cadr step) var) (null (cddr step))) 1)
                          ((and (eq (car step) '1-) (eq (cadr step) var) (null (cddr step))) -1)
                          ((and (member (car step) '(+ -)) (= (length step) 3)
                                (eq (cadr step) var)
                                (integerp (caddr step)) (/= (caddr step) 0))
                           (if (eq (car step) '+) (caddr step) (- (caddr step))))
                          ((and (eq (car step) '+) (= (length step) 3)
                                (eq (caddr step) var)
                                (integerp (cadr step)) (/= (cadr step) 0))
                           (cadr step))))))
    (when delta
      (values delta `(%induction-next ,var ,delta)))))

;;; --- %induction-version ---
;;; (%INDUCTION-VERSION V SIGN TYPED GENERIC): two expansions of one DO whose
;;; counting variable is stepped by the variable V. TYPED counts only when V has
;;; SIGN (:NONNEG or :NONPOS) for the whole loop; the compiler chooses between
;;; them by V's sign at entry (COMPILE-INDUCTION-VERSION). Anything else takes
;;; GENERIC. (%INDUCTION-SIGNED V SIGN FORM) is FORM, compiled knowing V's sign.
(setf (gethash '%induction-version *macros*)
      (lambda (form) (fifth form)))
(setf (gethash '%induction-signed *macros*)
      (lambda (form) (fourth form)))

;;; --- do ---
(defun %check-result-forms-for-declare (forms name)
  "Signal a PROGRAM-ERROR when FORMS holds a DECLARE, which is not a form."
  (when (some (lambda (f) (and (consp f) (eq (car f) 'declare))) forms)
    (error 'program-error
           :format-control "~A: a DECLARE cannot be a result form: ~S"
           :format-arguments (list name forms))))

(defun %form-size-within-p (x budget)
  "True when X has at most BUDGET conses (QUOTE not entered)."
  (let ((n budget))
    (labels ((walk (x)
               (when (and (consp x) (not (eq (car x) 'quote)))
                 (when (minusp (decf n)) (return-from %form-size-within-p nil))
                 (walk (car x))
                 (walk (cdr x)))))
      (walk x)
      t)))

(defun %find-induction-decl (x)
  "The first (%INDUCTION ...) declaration in the expansion X, or NIL."
  (cond ((atom x) nil)
        ((eq (car x) (quote quote)) nil)
        ((and (symbolp (car x)) (string= (symbol-name (car x)) "%INDUCTION")) x)
        (t (or (%find-induction-decl (car x)) (%find-induction-decl (cdr x))))))

(defun %do-fixnum-limit-version (form exp)
  "EXP, the expansion of the DO FORM, wrapped as (%INDUCTION-LIMIT-VERSION N EXP) when its counting variable's limit N is
   a variable that is not one of the DO's own: the compiler (COMPILE-INDUCTION-LIMIT-VERSION) then makes a copy in which
   N is a fixnum, entered when N is one at run time, unless it knows N already."
  (let* ((decl (%find-induction-decl exp))
         (lim (and decl (consp (cdr decl)) (consp (cddr decl)) (consp (cdddr decl)) (fourth decl))))
    (if (and lim (symbolp lim) (not (eq lim t)) (not (keywordp lim))
             (not (member lim (mapcar (lambda (vc) (if (consp vc) (car vc) vc)) (cadr form)) :test #'eq))
             (%form-size-within-p (cdddr form) 400))
        `(%induction-limit-version ,lim ,exp)
        exp)))

(setf (gethash '%induction-limit-version *macros*) (lambda (form) (third form)))

(setf (gethash 'do *macros*)
      (lambda (form)
        (%check-do-var-specs form)
        ;; A counting variable stepped by a variable V counts the way its end
        ;; test goes only for one sign of V. The compiler picks the copy by
        ;; V's sign (%INDUCTION-VERSION); the other copy does not count.
        (multiple-value-bind (exp vdelta) (%expand-do form t)
          (cond ((null vdelta) (%do-fixnum-limit-version form exp))
                ((%form-size-within-p (cdddr form) 400)
                 `(%induction-version ,(car vdelta) ,(cdr vdelta) ,exp
                                      ,(%expand-do form nil)))
                (t (%expand-do form nil))))))

(defun %do-delta-sign (decl)
  "(V . SIGN) for an (%INDUCTION VAR DELTA LIMIT INCLUSIVE-P ... :UP|:DOWN)
   declaration DECL whose DELTA is V or (- V); else NIL."
  (let ((delta (third decl)))
    (when (and decl (not (integerp delta)))
      (let ((up (member :up decl))
            (neg (consp delta)))
        (cons (if neg (cadr delta) delta)
              (if (eq (and up t) (not neg)) :nonneg :nonpos))))))

(defun %expand-do (form var-delta-p)
  "The expansion of the DO FORM, and, when its counting variable is stepped by
   a variable V (only when VAR-DELTA-P), (V . SIGN): SIGN is :NONNEG or
   :NONPOS, the sign of V for which the variable goes the way the end test
   ends it."
        ;; (do ((var init step) ...) (end-test result...) body...)
        ;; var-clause can be: (var init step), (var init), (var), or bare var
        (let* ((var-clauses (mapcar (lambda (vc) (if (symbolp vc) (list vc nil) vc))
                                    (cadr form)))
               (end-clause (caddr form))
               (body (cdddr form))
               (end-test (car end-clause))
               (result-forms (cdr end-clause))
               (loop-tag (gensym "DO-LOOP"))
               (vars (mapcar #'car var-clauses))
               (inits (mapcar #'cadr var-clauses))
               (has-step (mapcar (lambda (vc) (not (null (cddr vc)))) var-clauses))
               (steps (mapcar (lambda (vc) (if (cddr vc) (caddr vc) nil)) var-clauses))
               ;; For parallel step: use temporaries
               (temps (mapcar (lambda (v) (if (find v var-clauses :key #'car :test #'eq)
                                              (gensym (symbol-name v))
                                              nil))
                              vars))
               ;; A counting variable (see %DO-INDUCTION): declared for the
               ;; compiler to bound, and stepped by its own marked form. Its
               ;; step reads only itself, so it needs no temporary.
               (ind-decl nil)
               (ind-var nil)
               (comp-vars nil)
               (comp-decls nil))
          (%check-result-forms-for-declare result-forms 'do)
          (loop for v in vars for s in steps for hs in has-step
                when (and hs (not ind-var))
                  do (multiple-value-bind (decl next)
                         (%do-induction v s end-test
                                        ;; The exit a step past int64 takes,
                                        ;; when nothing after the loop reads V.
                                        (unless (%tree-mentions-p result-forms (list v))
                                          `(return ,(if result-forms
                                                        `(progn ,@result-forms)
                                                        nil)))
                                        vars)
                       (when (and decl (not var-delta-p) (not (integerp (third decl))))
                         (setq decl nil))
                       (when decl
                         (setq ind-decl decl ind-var v)
                         (setq steps (substitute next s steps :count 1 :test #'eq)))))
          ;; A variable stepped by a literal alongside the counting one takes
          ;; as many steps, so it is bounded too (%INDUCTION-COMPANION-RANGE).
          ;; Its step reads only itself as well.
          (when ind-var
            (loop for v in vars for s in steps for hs in has-step
                  when (and hs (not (eq v ind-var)) (not (member v comp-vars)))
                    do (multiple-value-bind (delta next) (%do-companion-step v s)
                         (when delta
                           (push v comp-vars)
                           (push `(%induction-companion ,v ,delta ,ind-var) comp-decls)
                           (setq steps (substitute next s steps :count 1 :test #'eq))))))
          (values
          (multiple-value-bind (decls real-body) (extract-declarations body)
            `(block nil
               (let ,(loop for v in vars for i in inits collect (list v i))
                 ,@(when vars `((declare (ignorable ,@vars))))
                 ,@(when ind-decl `((declare ,ind-decl ,@(reverse comp-decls))))
                 ,@decls
                 (tagbody
                  ,loop-tag
                  (if ,end-test
                      (return ,(if result-forms `(progn ,@result-forms) nil)))
                  ,@real-body
                  ,@(let ((stepping (loop for v in vars
                                          for s in steps
                                          for hs in has-step
                                          when hs collect (list v s))))
                      (cond
                        ((null stepping) nil)
                        ;; Single stepping variable: no parallel needed
                        ((null (cdr stepping))
                         `((setq ,(caar stepping) ,(cadar stepping))))
                        ;; Multiple stepping variables: parallel via temps
                        (t `((let ,(loop for v in vars
                                         for s in steps
                                         for hs in has-step
                                         for tmp in temps
                                         when (and hs (not (eq v ind-var))
                                                   (not (member v comp-vars)))
                                           collect `(,tmp ,s))
                               ,@(let ((tds (loop for v in vars
                                                  for hs in has-step
                                                  for tmp in temps
                                                  when (and hs (not (eq v ind-var))
                                                            (not (member v comp-vars)))
                                                  append (%step-temp-type-decls
                                                          decls v tmp))))
                                   (when tds `((declare ,@tds))))
                               ;; The counting variable last: its step
                               ;; may leave the loop, after the others.
                               ,@(loop for v in vars
                                        for s in steps
                                        for hs in has-step
                                        for tmp in temps
                                        when (and hs (not (eq v ind-var)))
                                          collect (if (member v comp-vars)
                                                      `(setq ,v ,s)
                                                      `(setq ,v ,tmp)))
                               ,@(when ind-var
                                   `((setq ,ind-var
                                           ,(nth (position ind-var vars) steps)))))))))
                  (go ,loop-tag)))))
          (%do-delta-sign ind-decl))))

;;; --- do* ---
(setf (gethash 'do* *macros*)
      (lambda (form)
        (%check-do-var-specs form)
        ;; (do* ((var init step) ...) (end-test result...) body...)
        ;; var-clause can be: (var init step), (var init), (var), or bare var
        (let* ((var-clauses (mapcar (lambda (vc) (if (symbolp vc) (list vc nil) vc))
                                    (cadr form)))
               (end-clause (caddr form))
               (body (cdddr form))
               (end-test (car end-clause))
               (result-forms (cdr end-clause)))
          (%check-result-forms-for-declare result-forms 'do*)
          (let ((loop-tag (gensym "DO*-LOOP")))
            (multiple-value-bind (decls real-body) (extract-declarations body)
              `(block nil
                 (let* ,(mapcar (lambda (vc) (list (car vc) (cadr vc))) var-clauses)
                   ,@(when var-clauses `((declare (ignorable ,@(mapcar #'car var-clauses)))))
                   ,@decls
                   (tagbody
                    ,loop-tag
                    (if ,end-test
                        (return ,(if result-forms `(progn ,@result-forms) nil)))
                    ,@real-body
                    ,@(loop for vc in var-clauses
                            when (cddr vc)
                            collect `(setq ,(car vc) ,(caddr vc)))
                    (go ,loop-tag)))))))))

;;; --- dolist ---
(defun %check-iteration-clause (form min max &optional (second-name nil))
  "Signal a PROGRAM-ERROR unless the (var count-or-list [result]) clause of the DOLIST / DOTIMES FORM is a
   list of MIN to MAX elements whose first is a symbol. SECOND-NAME names the second element in the message
   (DO-SYMBOLS and the like pass \"package\")."
  (let ((clause (cadr form)))
    (unless (and (consp clause) (symbolp (car clause)) (listp (cdr clause))
                 (<= min (length clause) max))
      (error 'program-error
             :format-control "~S: malformed iteration clause ~S (expected (var ~A [result]))"
             :format-arguments (list (car form) clause (or second-name (if (eq (car form) 'dolist) "list-form" "count-form")))))))

(defun %check-do-var-specs (form)
  "Signal a PROGRAM-ERROR for a DO / DO* variable spec that is not VAR or (VAR [INIT [STEP]])."
  (let ((specs (cadr form)))
    (unless (and (consp (cdr form)) (consp (cddr form)))
      (error 'program-error :format-control "~S: both the variable list and the end clause are required: ~S"
                            :format-arguments (list (car form) form)))
    (unless (listp specs)
      (error 'program-error :format-control "~S: the variable list must be a list: ~S"
                            :format-arguments (list (car form) specs)))
    (dolist (spec specs)
      (unless (or (and spec (symbolp spec))
                  (and (consp spec) (symbolp (car spec)) (car spec) (listp (cdr spec))
                       (<= (length spec) 3)))
        (error 'program-error :format-control "~S: malformed variable specification ~S"
                              :format-arguments (list (car form) spec))))))

(defun %check-prog-bindings (form)
  "Signal a PROGRAM-ERROR for a PROG / PROG* binding that is not VAR or (VAR [INIT])."
  (let ((specs (cadr form)))
    (unless (listp specs)
      (error 'program-error :format-control "~S: the binding list must be a list: ~S"
                            :format-arguments (list (car form) specs)))
    (dolist (spec specs)
      (unless (or (and spec (symbolp spec))
                  (and (consp spec) (symbolp (car spec)) (car spec) (listp (cdr spec))
                       (<= (length spec) 2)))
        (error 'program-error :format-control "~S: malformed binding ~S"
                              :format-arguments (list (car form) spec))))))

(setf (gethash 'dolist *macros*)
      (lambda (form)
        ;; (dolist (var list-form &optional result) body...)
        (%check-iteration-clause form 2 3)
        (let* ((var-clause (cadr form))
               (var (car var-clause))
               (list-form (cadr var-clause))
               (result-form (if (cddr var-clause) (caddr var-clause) nil))
               (body (cddr form))
               (list-var (gensym "LIST"))
               (elt-var (gensym "ELT"))
               (loop-tag (gensym "DOLIST-LOOP")))
          (%check-result-forms-for-declare (list result-form) 'dolist)
          ;; VAR is bound afresh for each element, as SBCL, CCL and ECL do
          ;; (CLHS leaves it to the implementation). A closure made in the body
          ;; keeps the element it was made for; with one binding assigned on
          ;; every iteration it would see NIL once the loop ends.
          (multiple-value-bind (decls real-body) (extract-declarations body)
            `(block nil
               (let ((,list-var ,list-form)
                     (,elt-var nil))
                 (tagbody
                  ,loop-tag
                  (if (endp ,list-var)
                      (return
                        ,(if result-form
                             ;; VAR is NIL here, which a type declared for
                             ;; the elements need not include: only SPECIAL
                             ;; carries over.
                             `(let ((,var nil))
                                (declare (ignorable ,var))
                                ,@(loop for d in decls
                                        append (loop for spec in (cdr d)
                                                     when (and (consp spec)
                                                               (eq (car spec) 'special))
                                                       collect `(declare ,spec)))
                                ,result-form)
                             nil)))
                  ;; Stepped here, as TAGBODY statements: as the first form
                  ;; of the LET body the SETQ costs a values reset per element.
                  (setq ,elt-var (car ,list-var))
                  (setq ,list-var (cdr ,list-var))
                  (let ((,var ,elt-var))
                    (declare (ignorable ,var))
                    ,@decls
                    ;; The body is a TAGBODY only when it has tags: an
                    ;; empty one still costs a dispatch on every iteration.
                    ,@(if (some #'atom real-body)
                          `((tagbody ,@real-body))
                          real-body))
                  (go ,loop-tag))))))))

;;; --- dotimes ---
(defun %dotimes-var-assigned-p (var forms)
  "True when VAR may be assigned inside FORMS: it is named after an assignment operator."
  (labels ((walk (x)
             (cond ((atom x) nil)
                   ((eq (car x) 'quote) nil)
                   ((and (symbolp (car x))
                         (member (car x) '(setq setf psetq psetf incf decf push pop pushnew
                                           shiftf rotatef multiple-value-setq remf))
                         (member var (cdr x)))
                    t)
                   (t (or (walk (car x)) (walk (cdr x)))))))
    (walk forms)))

(defun %mentions-double-literal-p (x)
  (cond ((typep x 'double-float) t)
        ((and (consp x) (eq (car x) (quote quote))) nil) ; a constant may be circular
        ((consp x) (or (%mentions-double-literal-p (car x)) (%mentions-double-literal-p (cdr x))))
        (t nil)))

(defun %dotimes-real-count-p (count-form fx-count var real-body result-form)
  "True when DOTIMES should bind its count variable again as a checked real: the count is a
   plain lexical variable that is not a fixnum already, nothing in the body or the result
   form assigns it, no closure can (it is not boxed), and the body works with double-float
   literals, where knowing the variable is a real lets the arithmetic stay raw."
  (and (not fx-count)
       (symbolp count-form) count-form (not (eq count-form var))
       (not (keywordp count-form))
       (not *cross-compiling*)
       (lookup-local count-form)
       (not (boxed-var-p count-form))
       (not (global-special-p count-form))
       (%mentions-double-literal-p real-body)
       (not (%dotimes-var-assigned-p count-form (cons result-form real-body)))
       (every #'consp real-body)))

(defun %declared-type-of-var-in-decls (decls var)
  "The type a (DECLARE (TYPE T VAR)) or short-form (DECLARE (BIT VAR)) among DECLS gives VAR, or NIL."
  (dolist (d decls nil)
    (when (and (consp d) (eq (car d) 'declare))
      (dolist (spec (cdr d))
        (when (and (consp spec) (symbolp (car spec)) (consp (cdr spec)))
          (cond ((and (member (car spec) '(type cl:type)) (member var (cddr spec)))
                 (return-from %declared-type-of-var-in-decls (cadr spec)))
                ((and (member (symbol-name (car spec))
                              '("INTEGER" "BIT" "REAL" "RATIONAL" "NUMBER" "FLOAT" "DOUBLE-FLOAT" "SINGLE-FLOAT")
                              :test #'string=)
                      (member var (cdr spec)))
                 (return-from %declared-type-of-var-in-decls (car spec)))))))))

(setf (gethash 'dotimes *macros*)
      (lambda (form)
        ;; (dotimes (var count-form &optional result) body...)
        (%check-iteration-clause form 2 3)
        (let* ((var-clause (cadr form))
               (var (car var-clause))
               (count-form (cadr var-clause))
               (result-form (if (cddr var-clause) (caddr var-clause) nil))
               (body (cddr form))
               (limit-var (gensym "LIMIT"))
               (check-form nil)
               (loop-tag (gensym "DOTIMES-LOOP"))
               ;; When the count form is statically a fixnum the LIMIT can be
               ;; declared too, so the loop test is a raw int64 compare. A
               ;; bignum count would InvalidCastException on that unbox, hence
               ;; the guard.
               (fx-count (progn
                           ;; The answer depends on the declarations in scope,
                           ;; so the expansion is not reused elsewhere.
                           (unless (integerp count-form)
                             (setf *expansion-unreusable* t))
                           (fixnum-typed-p count-form)))
               ;; The COUNTER is a fixnum whatever the count form is: it starts
               ;; at 0 and gains 1 per iteration, so it cannot leave fixnum range
               ;; in any run that finishes. Declaring it puts it in an Int64 slot
               ;; and removes the Fixnum allocated per iteration.
               ;; The LIMIT is a fixnum too. A count form not statically a
               ;; fixnum goes through %DOTIMES-LIMIT once, before the loop: a
               ;; fixnum count is itself, a count beyond int64 becomes the
               ;; largest (the counter cannot get there in any run that
               ;; finishes), and a non-integer real its ceiling, the first
               ;; counter value the old (>= counter count) test stopped at. The
               ;; loop test is then a raw int64 compare instead of a call that
               ;; compares a raw counter with a boxed limit on every iteration.
               ;; The counter is also a counting variable bounded by the
               ;; limit (see %INDUCTION-RANGE): with a literal count, or one
               ;; whose range is known, it gets that range, which is what
               ;; lets (* I 16) stay native where FIXNUM alone cannot.
               (fx-decl `((declare (fixnum ,limit-var ,var)
                                   (%induction ,var 1 ,limit-var nil)))))
          (%check-result-forms-for-declare (list result-form) 'dotimes)
          (multiple-value-bind (decls real-body) (extract-declarations body)
            ;; A variable declared narrower than a fixnum is checked at (safety 3) each time
            ;; round the loop, including the last, when it holds the count itself.
            (let ((user-type (%declared-type-of-var-in-decls decls var)))
              (when (and user-type (not (member user-type '(t fixnum integer cl:fixnum cl:integer))))
                (setf *expansion-unreusable* t)
                (when (eql (body-safety body) 3)
                  (setf check-form `(%check-declared-type ',user-type ,var)))))
            `(block nil
              (,@(if (%dotimes-real-count-p count-form fx-count var real-body result-form)
                     `(let ((,count-form (%require-real ,count-form))))
                     '(progn))
               (let ((,limit-var ,(if fx-count count-form `(%dotimes-limit ,count-form)))
                     (,var 0))
                 ,@fx-decl
                 ,@decls
                 (tagbody
                  ,loop-tag
                  ,@(when check-form (list check-form))
                  (if (>= ,var ,limit-var)
                      (return ,(or result-form nil)))
                  ,@real-body
                  ;; Fixnum counter: %dotimes-1+ asserts the incremented value
                  ;; fits int64 (this point is only reached while var < limit),
                  ;; enabling a raw native add on an Int64-slot counter where a
                  ;; plain (1+ var) could not prove the +1 stays in range.
                  (setq ,var (%dotimes-1+ ,var))
                  (go ,loop-tag)))))))))

;;; --- multiple-value-bind ---
(setf (gethash 'multiple-value-bind *macros*)
      (lambda (form)
        ;; (multiple-value-bind (v1 v2 ...) expr body...)
        ;;
        ;; The values are read out of the per-thread bind snapshot rather than a
        ;; MULTIPLE-VALUE-LIST: this form is how (gethash ...) / (floor ...) are
        ;; normally consumed, and a cons per value on every such call is the bulk
        ;; of what it cost.
        (let* ((vars (cadr form))
               (value-form (caddr form))
               (body (cdddr form))
               (primary-var (gensym "MVP"))
               (split (or (%mv-split-values vars value-form body)
                          (%mv-split-branches vars value-form body)
                          (%mv-split-macro vars value-form body)
                          (%mv-split-inline vars value-form body)
                          (%mv-split-floor vars value-form body)
                          (%mv-split-floor-forms vars value-form body)
                          (%mv-split-float-round vars value-form body)
                          (%mv-split-float-ffloor vars value-form body)
                          (%mv-split-gethash vars value-form body)
                          (%mv-split-parse-integer vars value-form body))))
          ;; The shortcut was chosen from the local functions in scope where the form was expanded,
          ;; and the analysis walks expand it outside the FLET / LABELS / MACROLET around it: the
          ;; compiler has to expand it again where it compiles it.
          (when split (setf *expansion-unreusable* t))
          (cond
            (split split)
            ;; One variable takes the first value, which is what a LET binding of the
            ;; form takes: no values are captured (about 13 ns a binding, and a
            ;; ROTATEF of two places is two of them).
            ((and (consp vars) (null (cdr vars)) (symbolp (car vars)) (car vars)
                  (not (keywordp (car vars))))
             `(let ((,(car vars) ,value-form)) ,@body))
            (t
          `(let* ((,primary-var (%mv-capture ,value-form))
                  ,@(loop for v in vars
                          for i from 0
                          collect `(,v (%mv-nth ,i))))
             (declare (ignorable ,primary-var))
             ,@body))))))

(defun %op-shadowed-p (name)
  "True when NAME names a local function (FLET / LABELS) or a MACROLET operator at the point
   being expanded: the multiple-value shortcuts below read the call as the global operator and
   must not be taken then."
  (or (local-function-entry name)
      (assoc name *lexical-operators*)))

(defun %floor-split-operands-p (op-form vars)
  "True when OP-FORM is (FLOOR A B) or (TRUNCATE A B) with A and B symbols or
   integers that none of VARS (the variables the values go to) is, and the
   operator and its remainder function are not locally rebound."
  (and (consp op-form)
       (member (car op-form) '(floor truncate))
       (= (length op-form) 3)
       (<= 1 (length vars) 2)
       (every (lambda (v) (and (symbolp v) v)) vars)
       (not (and (second vars) (eq (first vars) (second vars))))
       (every (lambda (x) (or (integerp x) (and (symbolp x) x (not (keywordp x)))))
              (cdr op-form))
       (not (member (third op-form) vars))
       (not (and (second vars) (member (second op-form) (cdr vars))))
       (not (%op-shadowed-p (car op-form)))
       (not (%op-shadowed-p (if (eq (car op-form) 'floor) 'mod 'rem)))))

(defun %mv-setq-split-floor (vars value-form)
  "(MULTIPLE-VALUE-SETQ (Q R) (FLOOR A B)) as (SETQ R (MOD A B)) and
   (SETQ Q (FLOOR A B)): MOD and REM are defined as the second values of FLOOR
   and TRUNCATE, so the pair is the same, and each is a single-value
   computation -- for fixnums an int64 operation with nothing boxed, where the
   two-value call built a multiple-value record and boxed both. The remainder
   is stored first so that A, read again for the quotient, has not changed (it
   is never R); no other code runs in between."
  (when (and (%floor-split-operands-p value-form vars)
             (every (lambda (v) (not (lookup-symbol-macro v))) vars))
    (let ((op (car value-form)) (a (cadr value-form)) (b (caddr value-form)))
      `(progn
         ,@(when (second vars)
             `((setq ,(second vars) (,(if (eq op 'floor) 'mod 'rem) ,a ,b))))
         (setq ,(first vars) (,op ,a ,b))))))

(defun %mv-split-floor-forms (vars value-form body)
  "Like %MV-SPLIT-FLOOR for (FLOOR A B) / (TRUNCATE A B) whose operands are
   arbitrary forms: each non-atomic operand is bound once, in order, to a
   fresh variable, and the split is taken over those."
  (when (and (consp value-form)
             (member (car value-form) '(floor truncate))
             (= (length value-form) 3)
             (some #'consp (cdr value-form))
             (not (%op-shadowed-p (car value-form))))
    (let* ((temps (mapcar (lambda (x) (if (consp x) (gensym "MVF") x))
                          (cdr value-form)))
           (inner (%mv-split-floor vars (cons (car value-form) temps) body)))
      (when inner
        `(let* ,(loop for x in (cdr value-form) for tm in temps
                      when (consp x) collect (list tm x))
           ,inner)))))

(defun %mv-split-inline-decls-p (decls params)
  "True when the declarations DECLS of an inline function's expansion can stand around the body of a
   MULTIPLE-VALUE-BIND at the call: they say nothing about a name other than PARAMS, and do not lower
   safety."
  (every (lambda (d)
           (every (lambda (spec)
                    (and (consp spec)
                         (case (car spec)
                           (optimize (notany (lambda (q)
                                               (and (consp q) (eq (car q) 'safety) (eql (cadr q) 0)))
                                             (cdr spec)))
                           ((special inline notinline ftype declaration) nil)
                           (type (every (lambda (n) (member n params)) (cddr spec)))
                           (t (every (lambda (n) (member n params)) (cdr spec))))))
                  (cdr d)))
         decls))

(defun %mv-split-inline (vars value-form body)
  "(MULTIPLE-VALUE-BIND VARS (F ARGS...) BODY...) with F an INLINE function whose expansion is
   (LET PARAMS (BLOCK F (VALUES X...))): the LET with the VALUES bound by VARS in its scope, which
   %MV-SPLIT-VALUES then turns into LETs (no values are captured and read back, and a variable bound
   from a typed parameter keeps its type). Not when BODY mentions one of the parameter names other than
   as one of VARS (the LET would capture it), or the block is returned from."
  (when (and (consp value-form) (symbolp (car value-form)) (car value-form)
             (consp vars)
             (every (lambda (v) (and (symbolp v) v (not (keywordp v)))) vars)
             (not (%op-shadowed-p (car value-form)))
             (not (special-operator-p (car value-form)))
             (not (find-macro-expander (car value-form)))
             (not (member (car value-form) '(values))))
    (let ((e (ignore-errors (maybe-expand-inline (car value-form) value-form))))
      ;; A body too large to substitute everywhere is substituted where the DEFUN being compiled has the
      ;; budget for it; an analysis walk expands before that is known, so its answer must not be kept.
      (when (and (null e) (null *large-inline-cell*) (gethash (car value-form) *inline-defs*))
        (setf *expansion-unreusable* t))
      (when (and (consp e) (eq (car e) 'let) (consp (cdr e)) (listp (cadr e))
                 (every (lambda (b) (or (symbolp b) (and (consp b) (symbolp (car b))))) (cadr e)))
        (let* ((inner (cddr e))
               (decls (loop while (and (consp (car inner)) (eq (caar inner) 'declare)) collect (pop inner)))
               (tail (and inner (null (cdr inner)) (car inner)))
               (blk (and (consp tail) (eq (car tail) 'block) (consp (cdr tail)) (symbolp (cadr tail))
                         (consp (cddr tail)) (null (cdddr tail))))
               (vals (if blk (caddr tail) tail))
               (params (mapcar (lambda (b) (if (consp b) (car b) b)) (cadr e))))
          (when (and (consp vals) (member (car vals) '(values let let*)) (listp (cdr vals)) (null (cdr (last vals)))
                     (not (and (member (car vals) '(let let*)) (%op-shadowed-p (car vals))))
                     (or (null blk) (not (%may-exit-block-p (cadr tail) (list vals))))
                     (%mv-split-inline-decls-p decls params)
                     (notany (lambda (p) (and (not (member p vars)) (%tree-mentions-p body (list p)))) params)
                     (notany (lambda (p) (and (not (member p vars)) (member p (cdr vars)))) params)
                     ;; A macro or symbol macro in BODY can name a parameter without showing it,
                     ;; and a special parameter is visible to whatever BODY calls.
                     (notany (lambda (p)
                               (and (not (member p vars))
                                    (or (special-var-p p) (%let-subst-hidden-reads-p body))))
                             params))
            (setf *expansion-unreusable* t)
            `(let ,(cadr e) ,@decls
               (multiple-value-bind ,vars ,vals ,@body))))))))

(defun %mv-split-values (vars value-form body)
  "(MULTIPLE-VALUE-BIND (A B C) (VALUES X Y) BODY...) as the LETs it means: X and Y evaluated in
   order, then A bound to the first, B to the second and C to NIL. No values are captured and read
   back (about 18 ns for the capture, whatever the count). Not for a VALUES that is rebound, or
   variables that are not distinct plain symbols."
  (when (and (consp value-form) (eq (car value-form) 'values)
             (listp (cdr value-form)) (null (cdr (last value-form)))
             (consp vars)
             (every (lambda (v) (and (symbolp v) v (not (keywordp v)))) vars)
             (= (length vars) (length (remove-duplicates vars)))
             (not (%op-shadowed-p 'values)))
    (setf *expansion-unreusable* t)
    (let* ((forms (cdr value-form))
           (temps (mapcar (lambda (f) (declare (ignore f)) (gensym "MVV")) forms)))
      `(let (,@(mapcar #'list temps forms))
         (declare (ignorable ,@temps))
         (let (,@(loop for v in vars
                       for i from 0
                       collect (list v (nth i temps))))
           ,@body)))))

;;; (MULTIPLE-VALUE-BIND (A B C D) (COND (T1 (VALUES ...)) (T (VALUES ...))) BODY...): the branches that
;;; end in VALUES store into temporaries in place of returning the values, and the variables are bound
;;; from the temporaries. The values are not captured and read back (about 25 ns whatever the count).

(defun %mvb-type-default (ty)
  "A value of type TY to start a temporary at, or :NONE for a type this does not know."
  (cond ((member ty '(fixnum integer bit)) 0)
        ((eq ty 'double-float) 0d0)
        ((eq ty 'single-float) 0f0)
        ((and (consp ty) (member (car ty) '(unsigned-byte signed-byte mod))) 0)
        ((and (consp ty) (eq (car ty) 'integer) (consp (cdr ty)) (integerp (cadr ty))
              (consp (cddr ty)) (integerp (caddr ty)))
         (if (<= (cadr ty) 0 (caddr ty)) 0 (cadr ty)))
        (t :none)))

(defun %mvb-declared-types (vars body)
  "An alist (VAR . TYPE) from the DECLARE forms leading BODY."
  (let ((alist '()))
    (dolist (f body)
      (unless (and (consp f) (eq (car f) 'declare)) (return))
      (dolist (spec (cdr f))
        (when (and (consp spec) (consp (cdr spec)))
          (cond ((eq (car spec) 'type)
                 (dolist (v (cddr spec))
                   (when (member v vars) (push (cons v (cadr spec)) alist))))
                ((member (car spec) '(fixnum double-float single-float integer bit))
                 (dolist (v (cdr spec))
                   (when (member v vars) (push (cons v (car spec)) alist))))))))
    alist))

(defvar *mvb-tail-hits* 0)

;;; Which temporaries of a MULTIPLE-VALUE-BIND split are always assigned an integer in [0, 2^64): every
;;; VALUES argument that reaches one is a u64 word expression (%U64-WORD-OPERAND-P), or a variable an
;;; enclosing LET / LET* of the tail binds to one and no form of its body assigns. *MVB-WORD-FLAGS* is a
;;; list parallel to the temporaries (T while every assignment so far is such a word); *MVB-WORD-VARS*
;;; holds the names known to hold one.
(defvar *mvb-word-flags* nil)
(defvar *mvb-word-vars* nil)

(defun %mvb-word-form-p (form)
  (or (and (symbolp form) form (member form *mvb-word-vars*) t)
      (and (consp form) (ignore-errors (%u64-word-operand-p form)) t)))

(defun %mvb-let-word-vars (op bindings body)
  "The names *MVB-WORD-VARS* holds after the BINDINGS of a LET or LET* of BODY: those whose init is a u64
   word, that are not special and that neither BODY nor an init form of the bindings assigns, on top of
   the earlier ones a binding of the same name does not hide."
  (let ((known *mvb-word-vars*) (cands '())
        (declared-special
          (loop for f in body
                while (and (consp f) (eq (car f) 'declare))
                append (loop for spec in (cdr f)
                             when (and (consp spec) (eq (car spec) 'special))
                               append (cdr spec)))))
    (dolist (b bindings)
      (when (and (consp b) (symbolp (car b)) (car b) (consp (cdr b)) (null (cddr b)))
        (let* ((v (car b))
               (word (let ((*mvb-word-vars* (if (eq op 'let) *mvb-word-vars* known)))
                       (%mvb-word-form-p (cadr b)))))
          (setf known (remove v known))
          (setf cands (remove v cands))
          (when word (push v cands) (push v known)))))
    (when cands
      (let* ((forms (append (loop for b in bindings
                                  when (and (consp b) (consp (cdr b))) collect (cadr b))
                            body))
             ;; A failed analysis says nothing about any of them.
             (mutated (handler-case
                          (find-mutated-and-captured-vars forms (mapcar (function var-name) cands))
                        (error () (mapcar (function var-name) cands)))))
        (setf known (remove-if (lambda (v) (and (member v cands)
                                                (or (special-var-p v)
                                                    (member v declared-special)
                                                    (member (var-name v) mutated :test (function string=)))))
                               known))))
    known))

(defun %mvb-tail-body (forms temps)
  "FORMS (a body: leading declarations, then forms) with its last form a tail; and whether every path
   through it sets all of TEMPS."
  (let ((decls (loop while (and (consp (car forms)) (eq (caar forms) 'declare)) collect (pop forms))))
    (if (null forms)
        (values (append decls nil) nil)
        (multiple-value-bind (last complete) (%mvb-tail (car (last forms)) temps)
          (values (append decls (butlast forms) (list last)) complete)))))

(defun %mvb-tail (form temps)
  "FORM, a form whose values are the values of the MULTIPLE-VALUE-BIND, rewritten to store them into
   TEMPS (in statement position); and whether every path through it sets all of TEMPS."
  (let ((n (length temps))
        (op (and (consp form) (symbolp (car form)) (car form))))
    (flet ((leaf ()
             (setf *mvb-word-flags* (mapcar (lambda (fl) (declare (ignore fl)) nil) *mvb-word-flags*))
             (cond ((null form) (values nil nil))
                   ((atom form) (values `(setq ,(car temps) ,form) (= n 1)))
                   (t (values `(multiple-value-setq ,temps ,form) t)))))
      (if (or (null op) (%op-shadowed-p op) (not (listp (cdr form))) (cdr (last form)))
          (leaf)
          (case op
            (values
             (incf *mvb-tail-hits*)
             (let* ((forms (cdr form)) (k (length forms)))
               (setf *mvb-word-flags*
                     (loop for fl in *mvb-word-flags* for i from 0
                           collect (and fl (< i k) (%mvb-word-form-p (nth i forms)))))
               (cond ((= k 0) (values nil nil))
                     (t (let ((assigned (mapcar (lambda (f)
                                                  ;; a variable known to hold a u64 word, said as the word
                                                  ;; the 64-bit lane reads without boxing it
                                                  (if (and (symbolp f) f (member f *mvb-word-vars*))
                                                      `(logand ,f #xFFFFFFFFFFFFFFFF)
                                                      f))
                                                (subseq forms 0 (min k n))))
                              (extra (nthcdr n forms)))
                          (values `(progn (setq ,@(loop for tm in temps for f in assigned append (list tm f)))
                                          ,@extra)
                                  (>= k n)))))))
            (progn
             (if (cdr form)
                 (multiple-value-bind (last complete) (%mvb-tail (car (last form)) temps)
                   (values `(progn ,@(butlast (cdr form)) ,last) complete))
                 (values nil nil)))
            (if
             (if (and (consp (cdr form)) (consp (cddr form)) (null (cddddr form)))
                 (multiple-value-bind (a ca) (%mvb-tail (caddr form) temps)
                   (if (cdddr form)
                       (multiple-value-bind (b cb) (%mvb-tail (cadddr form) temps)
                         (values `(if ,(cadr form) ,a ,b) (and ca cb)))
                       (values `(if ,(cadr form) ,a) nil)))
                 (leaf)))
            ((when unless)
             (if (consp (cdr form))
                 (multiple-value-bind (body complete) (%mvb-tail-body (cddr form) temps)
                   (declare (ignore complete))
                   (values `(,op ,(cadr form) ,@body) nil))
                 (leaf)))
            (cond
             (if (every (lambda (c) (and (consp c) (listp (cdr c)) (null (cdr (last c))))) (cdr form))
                 (let ((complete t) (clauses '()))
                   (dolist (c (cdr form))
                     (if (null (cdr c))
                         (progn (push `((setq ,(car temps) ,(car c))) clauses) (setq complete nil))
                         (multiple-value-bind (body cc) (%mvb-tail-body (cdr c) temps)
                           (push `(,(car c) ,@body) clauses)
                           (unless cc (setq complete nil)))))
                   (setq clauses (nreverse clauses))
                   (unless (and (cdr form) (eq (car (car (last (cdr form)))) t)) (setq complete nil))
                   (values `(cond ,@clauses) complete))
                 (leaf)))
            ((case ecase typecase etypecase)
             (if (and (consp (cdr form))
                      (every (lambda (c) (and (consp c) (listp (cdr c)) (null (cdr (last c))))) (cddr form)))
                 (let ((complete t) (clauses '()))
                   (dolist (c (cddr form))
                     (multiple-value-bind (body cc) (%mvb-tail-body (cdr c) temps)
                       (push `(,(car c) ,@body) clauses)
                       (unless cc (setq complete nil))))
                   (setq clauses (nreverse clauses))
                   (when (member op '(case typecase))
                     (let ((lastc (car (last (cddr form)))))
                       (unless (and lastc (member (car lastc) '(t otherwise))) (setq complete nil))))
                   (values `(,op ,(cadr form) ,@clauses) complete))
                 (leaf)))
            ((let let*)
             (if (and (consp (cdr form)) (listp (cadr form)))
                 (multiple-value-bind (body complete)
                     (let ((*mvb-word-vars* (%mvb-let-word-vars op (cadr form) (cddr form))))
                       (%mvb-tail-body (cddr form) temps))
                   (values `(,op ,(cadr form) ,@body) complete))
                 (leaf)))
            (t (leaf)))))))

(defun %mv-split-branches (vars value-form body)
  "(MULTIPLE-VALUE-BIND VARS (COND ... (VALUES ...)) BODY...), or the same over IF, PROGN, LET, WHEN,
   UNLESS and CASE, as the form with each tail that is a VALUES storing into temporaries and VARS
   bound from them. A tail that is another form stores its values with MULTIPLE-VALUE-SETQ. A
   temporary takes the declared type of its variable when every path sets every one."
  (when (and (consp value-form) (symbolp (car value-form))
             (member (car value-form) '(cond if progn let let* when unless case ecase typecase etypecase))
             (not (%op-shadowed-p (car value-form)))
             (consp vars) (consp (cdr vars))
             (every (lambda (v) (and (symbolp v) v (not (keywordp v)))) vars)
             (= (length vars) (length (remove-duplicates vars)))
             (not (%op-shadowed-p 'values))
             (not (%op-shadowed-p 'setq))
             (not (%op-shadowed-p 'multiple-value-setq)))
    (let* ((temps (mapcar (lambda (v) (declare (ignore v)) (gensym "MVB")) vars))
           (*mvb-tail-hits* 0)
           (*mvb-word-flags* (mapcar (lambda (v) (declare (ignore v)) t) vars))
           (*mvb-word-vars* nil))
      (multiple-value-bind (form complete) (%mvb-tail value-form temps)
        (when (> *mvb-tail-hits* 0)
          (setf *expansion-unreusable* t)
          (let* ((types (%mvb-declared-types vars body))
                 (typed (and complete
                             (loop for v in vars
                                   always (let ((ty (cdr (assoc v types))))
                                            (and ty (not (eq (%mvb-type-default ty) :none)))))))
                 ;; A temporary that only ever takes a u64 word, for a variable declared nothing, is a raw
                 ;; word slot of its own: no bignum is made to carry the value from the tail to the variable.
                 (words (and complete (not typed) (not *cross-compiling*)
                             (loop for v in vars for fl in *mvb-word-flags*
                                   collect (and fl (null (assoc v types))))))
                 (bindings (loop for tm in temps for v in vars for w in (or words (mapcar (lambda (v) (declare (ignore v)) nil) vars))
                                 collect (list tm (cond (typed (%mvb-type-default (cdr (assoc v types))))
                                                        (w 0)
                                                        (t nil))))))
            `(let ,bindings
               ,@(cond (typed
                        `((declare ,@(loop for tm in temps for v in vars
                                           collect `(type ,(cdr (assoc v types)) ,tm)))))
                       ((some #'identity words)
                        `((declare (type (unsigned-byte 64)
                                         ,@(loop for tm in temps for w in words when w collect tm))))))
               ,form
               (let ,(loop for v in vars for tm in temps collect (list v tm))
                 ,@body))))))))

(defun %mv-split-gethash (vars value-form body)
  "(MULTIPLE-VALUE-BIND (V P) (GETHASH K H [D]) BODY...) as one lookup that
   needs no values channel: GETHASH is asked for a marker only this expansion
   holds as its default, so a found entry is a value other than the marker and P is
   whether it is. V is then the value, or D when nothing was found. K, H and D are
   evaluated once, in order, before the lookup, as the call's arguments are. Only
   two variables take this shape; a single variable is the ordinary LET of the
   primary value."
  (when (and (consp value-form) (eq (car value-form) 'gethash)
             (consp (cdr value-form)) (consp (cddr value-form))
             (null (cdddr (cdr value-form)))
             (consp vars) (consp (cdr vars)) (null (cddr vars))
             (every (lambda (v) (and (symbolp v) v (not (keywordp v)))) vars)
             (not (eq (first vars) (second vars)))
             (not (%op-shadowed-p 'gethash))
             (not (%op-shadowed-p 'eq))
             (not (%op-shadowed-p 'not)))
    (let* ((k (gensym "K")) (h (gensym "H")) (d (gensym "D")) (v (gensym "V")) (m (gensym "M"))
           (marker (make-symbol "GETHASH-ABSENT")))
      `(let* ((,k ,(second value-form))
              (,h ,(third value-form))
              (,d ,(fourth value-form))
              (,m ',marker)
              (,v (gethash ,k ,h ,m)))
         (let ((,(first vars) (if (eq ,v ,m) ,d ,v))
               (,(second vars) (not (eq ,v ,m))))
           ,@body)))))

(defun %mv-split-parse-integer (vars value-form body)
  "(MULTIPLE-VALUE-BIND (V P) (PARSE-INTEGER S [:RADIX R]) BODY...) with P the
   length of S: without :JUNK-ALLOWED the parse must reach the end of the string,
   so the second value PARSE-INTEGER returns is always the upper bounding index,
   which is the length when no :END is given. S, then R, are evaluated once and
   in order; the call is the ordinary one-value call. Only two variables, and
   only the calls with no :START, :END or :JUNK-ALLOWED."
  (when (and (consp value-form) (eq (car value-form) 'parse-integer)
             (consp (cdr value-form))
             (or (null (cddr value-form))
                 (and (eq (third value-form) :radix)
                      (consp (cdddr value-form))
                      (null (cddddr value-form))))
             (consp vars) (consp (cdr vars)) (null (cddr vars))
             (every (lambda (v) (and (symbolp v) v (not (keywordp v)))) vars)
             (not (eq (first vars) (second vars)))
             (not (%op-shadowed-p 'parse-integer))
             (not (%op-shadowed-p 'length)))
    (let ((str (gensym "S")) (rad (gensym "R")) (val (gensym "V")))
      `(let* ((,str ,(second value-form))
              ,@(when (cddr value-form) `((,rad ,(fourth value-form))))
              (,val (parse-integer ,str ,@(when (cddr value-form) `(:radix ,rad)))))
         (let ((,(first vars) ,val)
               (,(second vars) (length ,str)))
           ,@body)))))

(defun %mv-split-floor (vars value-form body)
  "(MULTIPLE-VALUE-BIND (Q R) (FLOOR A B) BODY...) as a LET* of (FLOOR A B)
   and (MOD A B) -- TRUNCATE and REM likewise; see %MV-SETQ-SPLIT-FLOOR. With
   Q and R declared FIXNUM nothing is boxed."
  (when (%floor-split-operands-p value-form vars)
    (let ((op (car value-form)) (a (cadr value-form)) (b (caddr value-form)))
      ;; The remainder is bound first, so that A read for the quotient is
      ;; still the outer binding when it has the quotient variable's name.
      `(let* (,@(when (second vars)
                  `((,(second vars) (,(if (eq op 'floor) 'mod 'rem) ,a ,b))))
              (,(first vars) (,op ,a ,b)))
         ,@body))))

(defun %mv-split-float-round (vars value-form body)
  "(MULTIPLE-VALUE-BIND (Q R) (FLOOR X) BODY...) with X a float of a statically
   known format -- TRUNCATE, CEILING and ROUND likewise -- as X rounded to a
   float of that format (FFLOOR and the rest), Q its integer and R X minus it,
   each a single-value computation on raw floats. The remainder subtracts the
   rounded value plus zero, as the generic entry does, so a -0.0 X keeps a
   -0.0 remainder."
  (when (and (consp value-form)
             (member (car value-form) '(floor truncate ceiling round))
             (consp (cdr value-form)) (null (cddr value-form))
             (<= 1 (length vars) 2)
             (every (lambda (v) (and (symbolp v) v)) vars)
             (not (and (second vars) (eq (first vars) (second vars))))
             (notany #'%op-shadowed-p '(ffloor ftruncate fceiling fround + -)))
    (unless (numberp (cadr value-form))
      (setf *expansion-unreusable* t))
    (let ((kind (%float-round-arg-kind (car value-form) (cdr value-form))))
      (when kind
        (if (null (cdr vars))
            `(let ((,(first vars) ,value-form)) ,@body)
            (let ((fx (gensym "FX")) (ft (gensym "FT"))
                  (fop (car (find (car value-form) +float-round-ops+ :key #'second)))
                  (ty (if (eq kind :single) 'single-float 'double-float)))
              `(let ((,fx ,(cadr value-form)))
                 (declare (type ,ty ,fx))
                 (let ((,ft (,fop ,fx)))
                   (declare (type ,ty ,ft))
                   (let ((,(first vars) (,(car value-form) ,ft))
                         (,(second vars) (- ,fx (+ ,ft ,(if (eq kind :single) 0f0 0d0)))))
                     ,@body)))))))))

(defun %mv-split-float-ffloor (vars value-form body)
  "(MULTIPLE-VALUE-BIND (Q R) (FFLOOR X [Y]) BODY...) on raw floats."
  (when (and (consp value-form)
             (member (car value-form) '(ffloor fceiling ftruncate fround))
             (consp (cdr value-form)) (null (cdddr value-form))
             (<= 1 (length vars) 2)
             (every (lambda (v) (and (symbolp v) v)) vars)
             (not (and (second vars) (eq (first vars) (second vars))))
             (not (member (cadr value-form) vars))
             (not (and (cddr value-form) (member (caddr value-form) (cdr vars))))
             (notany #'%op-shadowed-p
                     '(ffloor ftruncate fceiling fround + - *)))
    (unless (numberp (cadr value-form))
      (setf *expansion-unreusable* t))
    (let ((kind (%float-round-arg-kind (car value-form) (cdr value-form))))
      (when kind
        (if (null (cdr vars))
            `(let ((,(first vars) ,value-form)) ,@body)
            (let* ((two (cddr value-form))
                   (a (cadr value-form))
                   (b (caddr value-form))
                   (fa (gensym "FA")) (fb (gensym "FB")) (q (gensym "FQ"))
                   (ty (if (eq kind :single) 'single-float 'double-float))
                   (zero (if (eq kind :single) 0f0 0d0))
                   (r (if two
                          `(- ,fa (* ,q ,fb))
                          `(- ,fa (+ ,q ,zero)))))
              ;; An operand may be a fixnum beside a float one: it is converted to the format.
              `(let ((,fa (float ,a ,zero)) ,@(when two `((,fb (float ,b ,zero)))))
                 (declare (type ,ty ,fa ,@(when two `(,fb))))
                 (let ((,q (,(car value-form) ,fa ,@(when two `(,fb)))))
                   (declare (type ,ty ,q))
                   (let ((,(first vars) ,q) (,(second vars) ,r))
                     ,@body)))))))))

;;; --- dotcl:async / dotcl:await (step B) ---------------------------
;;; (dotcl:async BODY...) CPS-transforms BODY into a chain of dotcl:%async-bind /
;;; %async-return calls and evaluates to a .NET Task. (dotcl:await E) suspends
;;; until E's Task completes and yields its value, WITHOUT blocking the thread
;;; (the continuation runs via ContinueWith). Contrast dotnet:await, which BLOCKS.
;;;
;;; Symbols live in the DOTCL package (not COMMON-LISP), so the *macros* keys and
;;; the predicates below resolve them via FIND-SYMBOL "...","DOTCL": both because
;;; non-CL symbols are package-specific (user code must reference dotcl:async to
;;; hit the same symbol the macro is keyed on) and because host SBCL has no DOTCL
;;; package during cross-compile (find-package returns nil -> harmless fallback).
;;;
;;; Await may appear in a progn, a let* / let binding, an IF (and so WHEN, UNLESS,
;;; COND, CASE, AND, OR), a SETQ, an argument of a function call, THE, the form of
;;; MULTIPLE-VALUE-BIND, HANDLER-CASE / HANDLER-BIND / UNWIND-PROTECT / RESTART-CASE,
;;; and in a BLOCK or TAGBODY, so DOTIMES, DOLIST, DO and LOOP work. (await E)
;;; requires E itself synchronous (no nested await: use let*). A form with an await in
;;; any other position (a lambda body, a special form not listed) is rejected with an
;;; error. A RETURN-FROM or GO cannot leave a HANDLER-CASE, UNWIND-PROTECT,
;;; HANDLER-BIND or RESTART-CASE that has an await in it, because its body runs as a
;;; task of its own. Out of scope: special-variable bindings, and multiple values
;;; spanning an await (the continuation runs on a thread-pool thread).

(defun %async-bind-sym ()
  (or (find-symbol "%ASYNC-BIND" "DOTCL") (intern "%ASYNC-BIND" "DOTCL")))
(defun %async-return-sym ()
  (or (find-symbol "%ASYNC-RETURN" "DOTCL") (intern "%ASYNC-RETURN" "DOTCL")))
(defun %async-return-mv-sym ()
  (or (find-symbol "%ASYNC-RETURN-MV" "DOTCL") (intern "%ASYNC-RETURN-MV" "DOTCL")))

(defun %async-terminal-k ()
  "The continuation that ends an (async ...) block: it takes however many values
   the block produced and parks them in the Task. &REST rather than one parameter
   because the value is delivered with MULTIPLE-VALUE-CALL; (values 1 2 3) as the
   block's last form must not decay to 1 on the way out."
  (let ((vs (gensym "AVS")))
    `(lambda (&rest ,vs) (,(%async-return-mv-sym) ,vs))))
(defun %async-await-sym ()
  (or (find-symbol "AWAIT" "DOTCL") (intern "AWAIT" "DOTCL")))
(defun %async-async-sym ()
  (or (find-symbol "ASYNC" "DOTCL") (intern "ASYNC" "DOTCL")))
(defun %async-with-handlers-sym ()
  (or (find-symbol "%ASYNC-WITH-HANDLERS" "DOTCL") (intern "%ASYNC-WITH-HANDLERS" "DOTCL")))
(defun %async-unwind-protect-sym ()
  (or (find-symbol "%ASYNC-UNWIND-PROTECT" "DOTCL") (intern "%ASYNC-UNWIND-PROTECT" "DOTCL")))
(defun %async-try-sym ()
  (or (find-symbol "%ASYNC-TRY" "DOTCL") (intern "%ASYNC-TRY" "DOTCL")))
(defun %async-restart-sym ()
  (or (find-symbol "%ASYNC-RESTART" "DOTCL") (intern "%ASYNC-RESTART" "DOTCL")))
(defun %async-decline-sym ()
  (or (find-symbol "%ASYNC-DECLINE" "DOTCL") (intern "%ASYNC-DECLINE" "DOTCL")))

(defun %async-contains-await-p (form)
  "True if FORM contains a (dotcl:await ...) outside a nested (dotcl:async ...)
   or quote."
  (cond ((atom form) nil)
        ((eq (car form) 'quote) nil)
        ((eq (car form) (%async-async-sym)) nil)
        ((eq (car form) (%async-await-sym)) t)
        (t (some #'%async-contains-await-p form))))

;;; Loops. A BLOCK or TAGBODY with an await in it is rewritten as continuation
;;; functions, so a RETURN-FROM or GO that reaches it from inside, await or not, must
;;; call the continuation rather than leave by a non-local exit that no longer exists.
;;; These two lists name the blocks (name . continuation variable) and tags (tag .
;;; local function) that were rewritten, innermost first, for the extent of the
;;; rewriting of their bodies.
(defvar *async-blocks* nil)
(defvar *async-tags* nil)

(defun %async-transfer-p (form)
  "True if FORM is a RETURN-FROM / RETURN / GO to a block or tag rewritten as
   continuations."
  (and (consp form)
       (cond ((eq (car form) 'return-from)
              (and (consp (cdr form)) (assoc (cadr form) *async-blocks*) t))
             ((eq (car form) 'return) (and (assoc nil *async-blocks*) t))
             ((eq (car form) 'go)
              (and (consp (cdr form)) (assoc (cadr form) *async-tags* :test #'eql) t))
             (t nil))))

(defun %async-needs-cps-p (form)
  "True if FORM contains an await, or a transfer to an enclosing rewritten block or
   tagbody: either way it cannot run as ordinary synchronous code."
  (cond ((atom form) nil)
        ((eq (car form) 'quote) nil)
        ((eq (car form) (%async-async-sym)) nil)
        ((eq (car form) (%async-await-sym)) t)
        ((%async-transfer-p form) t)
        (t (loop for tail = form then (cdr tail)
                 while (consp tail)
                 thereis (%async-needs-cps-p (car tail))))))

(defun %async-await-form-p (form)
  (and (consp form) (eq (car form) (%async-await-sym))))

(defun %async-binding-parts (b)
  "Normalize a let/let* binding to (values var init-form)."
  (cond ((symbolp b) (values b nil))
        ((null (cdr b)) (values (car b) nil))
        (t (values (car b) (cadr b)))))

(defun %async-var (k)
  "K itself when it is a symbol, so a continuation used in several branches is
   named once rather than copied into each."
  (if (symbolp k) k (gensym "K")))

(defun %async-wrap-k (kv k body)
  "BODY with the continuation form K bound to the variable KV, unless K is KV."
  (if (eq kv k) body `(let ((,kv ,k)) ,body)))

(defun %async-simple-arg-p (form)
  "True for an argument that needs no temporary: a constant."
  (or (and (atom form) (not (symbolp form)))
      (keywordp form) (eq form t) (null form)
      (and (consp form) (member (car form) '(quote function)))))

(defun %async-cps-call (form k)
  "CPS (f a1 ... an) where an argument contains await: evaluate the arguments in
   order into temporaries, then call."
  (let* ((temps nil)
         (args (mapcar (lambda (a)
                         (if (%async-simple-arg-p a)
                             a
                             (let ((tmp (gensym "ARG")))
                               (push (list tmp a) temps)
                               tmp)))
                       (cdr form))))
    (%async-cps `(let* ,(nreverse temps) (,(car form) ,@args)) k)))

(defun %async-cps-if (test then else k)
  (let* ((kv (%async-var k))
         (branches
           (lambda (tform)
             `(if ,tform
                  ,(%async-cps then kv)
                  ,(%async-cps else kv)))))
    (%async-wrap-k
     kv k
     (if (%async-needs-cps-p test)
         (let ((tv (gensym "TEST")) (ig (gensym "IG")))
           (%async-cps test `(lambda (,tv &rest ,ig)
                               (declare (ignore ,ig))
                               ,(funcall branches tv))))
         (funcall branches test)))))

(defun %async-cps-setq (pairs k)
  (cond ((null pairs) `(funcall ,k nil))
        ((cddr pairs)
         (%async-cps `(progn ,@(loop for (var val) on pairs by #'cddr
                                     collect `(setq ,var ,val)))
                     k))
        (t (let ((tmp (gensym "SET")))
             (%async-cps `(let* ((,tmp ,(cadr pairs))) (setq ,(car pairs) ,tmp)) k)))))

(defun %async-cps-block (name body k)
  (let ((kv (%async-var k)))
    (%async-wrap-k kv k
                   (let ((*async-blocks* (acons name kv *async-blocks*)))
                     (%async-cps-seq body kv)))))

(defun %async-cps-return-from (name value k)
  (declare (ignore k))
  (let ((target (assoc name *async-blocks*)))
    (if target
        (%async-cps value (cdr target))
        (error "ASYNC: RETURN-FROM ~S leaves the async form" name))))

(defun %async-tagbody-segments (items)
  "Split the body of a TAGBODY into (tag . forms) segments; the first has tag NIL."
  (let ((segments (list (list nil))))
    (dolist (item items)
      (if (consp item)
          (push item (cdr (car segments)))
          (push (list item) segments)))
    (mapcar (lambda (s) (cons (car s) (reverse (cdr s)))) (reverse segments))))

(defun %async-cps-tagbody (items k)
  "A TAGBODY with an await in it: each stretch between tags becomes a local function
   that runs its forms and then calls the next, and (go tag) calls the stretch's
   function. The value of the TAGBODY is NIL, passed to K at the end."
  (let* ((kv (%async-var k))
         (count (gensym "GO-COUNT"))
         (segments (%async-tagbody-segments items))
         (names (mapcar (lambda (s) (declare (ignore s)) (gensym "TAGBODY-SEG")) segments))
         (*async-tags* (append (loop for s in segments
                                     for n in names
                                     when (car s) collect (list* (car s) n count))
                               *async-tags*)))
    (%async-wrap-k
     kv k
     `(let ((,count 0)) (labels ,(loop for s in segments
                     for (n next) on names
                     collect (let ((ig (gensym "IG")))
                               `(,n ()
                                    ,(%async-cps-seq
                                      (cdr s)
                                      (if next
                                          `(lambda (&rest ,ig)
                                             (declare (ignore ,ig))
                                             (,next))
                                          `(lambda (&rest ,ig)
                                             (declare (ignore ,ig))
                                             (funcall ,kv nil)))))))
        (,(first names)))))))

(defun %async-bounce-form (call)
  "CALL, run on a fresh stack: through an already completed task, whose
   continuation %ASYNC-BIND hands to the thread pool."
  (let ((ig (gensym "IG")))
    `(,(%async-bind-sym)
      (,(or (find-symbol "STATIC" "DOTNET") (intern "STATIC" "DOTNET"))
       "System.Threading.Tasks.Task" "CompletedTask")
      (lambda (,ig) (declare (ignore ,ig)) ,call))))

(defun %async-cps-go (tag)
  "Call the stretch TAG names. A loop that never actually waits would grow the stack
   by a call per iteration, so every 256th jump goes through a task instead."
  (let ((target (assoc tag *async-tags* :test #'eql)))
    (if target
        (destructuring-bind (name . count) (cdr target)
          `(if (< (setq ,count (1+ ,count)) 256)
               (,name)
               (progn (setq ,count 0)
                      ,(%async-bounce-form `(,name)))))
        (error "ASYNC: GO ~S leaves the async form" tag))))

(defun %async-cps-the (type value k)
  (let ((tmp (gensym "THE")))
    (%async-cps `(let* ((,tmp ,value)) (the ,type ,tmp)) k)))

(defun %async-cps-mv-call (fn forms k)
  "(multiple-value-call #'(lambda ...) forms...), what MULTIPLE-VALUE-BIND expands
   to, with an await in the lambda's body: the forms run synchronously and the
   body is CPS'd."
  (let ((ll (cadr (cadr fn)))
        (body (cddr (cadr fn))))
    (multiple-value-bind (decls forms-body) (%async-split-decls body)
      `(multiple-value-call
           (lambda ,ll ,@decls ,(%async-cps-seq forms-body k))
         ,@forms))))

(defun %async-split-decls (body)
  "The leading (declare ...) forms of BODY, without the compiler's internal
   %INDUCTION notes, and the rest. The notes describe a loop the rewriting has
   already taken apart."
  (let ((decls nil))
    (loop while (and (consp body) (consp (car body)) (eq (caar body) 'declare))
          do (let ((specs (remove-if (lambda (spec)
                                       (and (consp spec) (symbolp (car spec))
                                            (string= (symbol-name (car spec)) "%INDUCTION")))
                                     (cdar body))))
               (when specs (push `(declare ,@specs) decls))
               (setq body (cdr body))))
    (values (nreverse decls) body)))

(defun %async-decls-for (decls var)
  "The parts of DECLS that concern VAR, as one DECLARE (or nothing)."
  (let ((out nil))
    (dolist (d decls)
      (dolist (spec (cdr d))
        (when (consp spec)
          (let ((head (car spec)))
            (cond ((member head '(ignore ignorable special dynamic-extent))
                   (when (member var (cdr spec)) (push `(,head ,var) out)))
                  ((eq head 'type)
                   (when (member var (cddr spec)) (push `(type ,(cadr spec) ,var) out)))
                  ((and (symbolp head) (not (member head '(optimize inline notinline ftype
                                                           declaration))))
                   (when (member var (cdr spec)) (push `(,head ,var) out))))))))
    (when out `((declare ,@(nreverse out))))))

(defun %async-cps (form k)
  "Return a form that computes FORM and passes the result to continuation K
   (a form denoting a 1-arg function), yielding a Task."
  (cond
    ;; Fully synchronous subexpression: hand its value(s) straight to K.
    ;; MULTIPLE-VALUE-CALL, not FUNCALL: when this form is the block's last one,
    ;; K is the terminal continuation and all its values must survive. Binder
    ;; continuations take a primary parameter plus &rest, so extra values are
    ;; dropped there exactly as (let ((x (floor 7 2)))) drops them.
    ((not (%async-needs-cps-p form)) `(multiple-value-call ,k ,form))
    ;; (await E): E must be synchronous.
    ((%async-await-form-p form)
     (let ((e (cadr form)))
       (when (%async-contains-await-p e)
         (error "ASYNC: nested await inside (await ...) is unsupported; use let*: ~S" form))
       `(,(%async-bind-sym) ,e ,k)))
    ((consp form)
     (case (car form)
       ((progn) (%async-cps-seq (cdr form) k))
       ((let*) (%async-cps-let* (cadr form) (cddr form) k))
       ((let) (%async-cps-let (cadr form) (cddr form) k))
       ((if) (%async-cps-if (cadr form) (caddr form) (cadddr form) k))
       ((setq) (%async-cps-setq (cdr form) k))
       ((the) (%async-cps-the (cadr form) (caddr form) k))
       ((block) (%async-cps-block (cadr form) (cddr form) k))
       ((return-from) (%async-cps-return-from (cadr form) (caddr form) k))
       ((tagbody) (%async-cps-tagbody (cdr form) k))
       ((go) (%async-cps-go (cadr form)))
       ;; Control that leaves the form by an exit inside a separate task cannot
       ;; target a block or tag outside it: those are not visible there.
       ((handler-bind)
        (let ((*async-blocks* nil) (*async-tags* nil))
          (%async-cps-handler-bind (cadr form) (cddr form) k)))
       ((unwind-protect)
        (let ((*async-blocks* nil) (*async-tags* nil))
          (%async-cps-unwind-protect (cadr form) (cddr form) k)))
       ((handler-case)
        (let ((*async-blocks* nil) (*async-tags* nil))
          (%async-cps-handler-case (cadr form) (cddr form) k)))
       ((restart-case)
        (let ((*async-blocks* nil) (*async-tags* nil))
          (%async-cps-restart-case (cadr form) (cddr form) k)))
       ((multiple-value-call)
        (let ((fn (cadr form)))
          (if (and (consp fn) (member (car fn) '(function lambda))
                   (or (eq (car fn) 'lambda) (and (consp (cadr fn)) (eq (car (cadr fn)) 'lambda))))
              (%async-cps-mv-call (if (eq (car fn) 'lambda) `(function ,fn) fn) (cddr form) k)
              (error "ASYNC: unsupported form containing await: ~S" form))))
       (t
        ;; Unknown operator: if it's a macro (e.g. with-simple-restart ->
        ;; restart-case, when/unless/cond -> if/progn), expand once and re-CPS the
        ;; result, so any macro that bottoms out in a CPS-handled special form works
        ;; across await without enumerating every wrapper here.
        (let* ((op (car form))
               (expander (and (symbolp op) (find-macro-expander op))))
          (cond
            (expander (%async-cps (cached-macroexpand form expander) k))
            ((and (symbolp op) (macro-function op))
             (let ((expansion (macroexpand-1 form)))
               (if (eq expansion form)
                   (error "ASYNC: unsupported form containing await: ~S" form)
                   (%async-cps expansion k))))
            ;; An ordinary function: its arguments are evaluated in order, so an
            ;; await in one is hoisted into a binding ahead of the call.
            ((and (symbolp op) (not (special-operator-p op)))
             (%async-cps-call form k))
            (t (error "ASYNC: unsupported form containing await: ~S~%~
                       Move the await into a let* binding or a progn statement." form)))))))
    (t (error "ASYNC: cannot transform ~S" form))))

(defun %async-cps-handler-case (body clauses k)
  "CPS a (handler-case BODY (type (var) h...) ... [(:no-error (v...) n...)]) containing
   await. BODY runs to a Task via %async-try; on fault the macro-built dispatch
   typecase's over the condition, running the matching clause (also CPS'd) or
   declining to re-raise. A :no-error clause runs (also CPS'd) only on the success
   path, bound to the body's value; never after a handled fault, matching CL
   handler-case. Async is single-valued, so the :no-error lambda-list binds one value
   (extra optionals default, &rest is nil)."
  (let* ((no-error (assoc :no-error clauses))
         (err-clauses (remove no-error clauses))
         (c (gensym "HCC")) (v (gensym "HCV"))
         ;; Success terminal continuation: when a :no-error clause is present,
         ;; bind its first lambda-list param to the body value and run its body
         ;; (CPS'd, may itself await) before %async-return; otherwise return the
         ;; body value directly. A handled fault uses its own kont, so :no-error
         ;; never runs after a handler: matching CL handler-case.
         (ne-ll (and no-error (cadr no-error)))
         (nev (gensym "NEV"))
         ;; The :no-error body may itself await, so it must be CPS'd. Its
         ;; lambda-list (e.g. (v), (&rest vals), (a &optional b)) is bound by a
         ;; real lambda applied to the body's values: leaning on normal
         ;; lambda-list processing rather than re-deriving binding semantics.
         ;; All values are passed, as CL's handler-case :no-error receives them.
         (success-kont
           (if no-error
               `(lambda (&rest ,v)
                  (apply (lambda ,ne-ll
                           ,(%async-cps-seq (cddr no-error)
                                            (%async-terminal-k)))
                         ,v))
               (%async-terminal-k))))
    `(,(%async-bind-sym)
       (,(%async-try-sym)
         ;; clause type-specifiers: a matching SIGNAL in the body unwinds as a fault
         (list ,@(mapcar (lambda (clause) `(quote ,(car clause))) err-clauses))
         (lambda () ,(%async-cps body success-kont))
         (lambda (,c)
           (typecase ,c
             ,@(mapcar
                (lambda (clause)
                  (let* ((type (car clause))
                         (ll (cadr clause))
                         (var (and ll (car ll)))
                         (hbody (cddr clause))
                         (kont (%async-terminal-k)))
                    `(,type ,(if var
                                 `(let ((,var ,c)) ,(%async-cps-seq hbody kont))
                                 (%async-cps-seq hbody kont)))))
                err-clauses)
             (t (,(%async-decline-sym))))))
       ,k)))

(defun %async-restart-clause-parts (clause)
  "Parse one restart-case clause (name (params...) [:report/:interactive/:test x]* body...).
   Returns (values name-string params body). Keyword options are skipped (they affect
   only interactive reporting, irrelevant to async dispatch which targets by name)."
  (let ((name (car clause))
        (params (cadr clause))
        (rest (cddr clause)))
    (loop while (and rest (member (car rest) '(:report :interactive :test)))
          do (setf rest (cddr rest)))
    (values (symbol-name name) params rest)))

(defun %async-cps-restart-case (body clauses k)
  "CPS a (restart-case BODY (name (params...) [opts]* h...) ...) containing await.
   BODY runs to a Task via %async-restart under a pushed restart cluster (visible to
   find-restart / invoke-restart across awaits, since %async-bind snapshots the
   restart stack). On normal completion BODY's value flows to K. When the body (or a
   continuation) invoke-restarts one of these restarts, %async-restart catches the
   tagged transfer and calls the dispatch fn (name args) -> the matching clause's CPS'd
   body, with its params bound to the invoke-restart arguments."
  (let ((nm (gensym "RCNAME")) (as (gensym "RCARGS")) (v (gensym "RCV")))
    `(,(%async-bind-sym)
       (,(%async-restart-sym)
         ;; restart name strings, declared order
         (list ,@(mapcar (lambda (clause)
                           (symbol-name (car clause)))
                         clauses))
         (lambda () ,(%async-cps body (%async-terminal-k)))
         (lambda (,nm ,as)
           (cond
             ,@(mapcar
                (lambda (clause)
                  (multiple-value-bind (name params hbody)
                      (%async-restart-clause-parts clause)
                    `((string= ,nm ,name)
                      ;; bind clause params to the invoke-restart args via a real
                      ;; lambda applied to the arg list (handles (), (x), (&rest a)...).
                      (apply (lambda ,params
                               ,(%async-cps-seq hbody
                                                (%async-terminal-k)))
                             ,as))))
                clauses)
             (t (,(%async-return-sym) nil)))))
       ,k)))

(defun %async-cps-unwind-protect (protected cleanup k)
  "CPS a (unwind-protect PROTECTED CLEANUP...) containing await. PROTECTED and the
   CLEANUP progn each run to a Task; %async-unwind-protect runs cleanup after the
   protected form settles (success or fault) and propagates the protected outcome."
  (let ((bv (gensym "UPB")) (cv (gensym "UPC")))
    `(,(%async-bind-sym)
       (,(%async-unwind-protect-sym)
         (lambda () ,(%async-cps protected (%async-terminal-k)))
         (lambda () ,(%async-cps-seq cleanup (%async-terminal-k))))
       ,k)))

(defun %async-cps-handler-bind (bindings body k)
  "CPS a (handler-bind ((type fn)...) BODY) that contains await. The cluster is
   established via %async-with-handlers and snapshotted by the body's %async-bind
   calls, so the handlers stay active across awaits inside BODY. The body runs to a
   Task (terminal %async-return); its value is then threaded to K."
  (let ((v (gensym "HBV")))
    `(,(%async-bind-sym)
       (,(%async-with-handlers-sym)
         (list ,@(mapcar (lambda (b) `(cons ',(car b) ,(cadr b))) bindings))
         (lambda () ,(%async-cps-seq body (%async-terminal-k))))
       ,k)))

(defun %async-cps-seq (forms k)
  "CPS a sequence (implicit progn); the last form supplies the value."
  (cond
    ((null forms) `(funcall ,k nil))
    ((null (cdr forms)) (%async-cps (car forms) k))
    (t (let ((s (car forms)))
         (if (%async-needs-cps-p s)
             ;; await statement: discard its value(s), then run the rest.
             (let ((ig (gensym "IG")) (igr (gensym "IGR")))
               (%async-cps s `(lambda (,ig &rest ,igr)
                                (declare (ignore ,ig ,igr))
                                ,(%async-cps-seq (cdr forms) k))))
             ;; synchronous statement: run for effect, then the rest (a Task).
             `(progn ,s ,(%async-cps-seq (cdr forms) k)))))))

(defun %async-cps-let* (bindings body k &optional (decls nil decls-p))
  (unless decls-p
    (multiple-value-setq (decls body) (%async-split-decls body)))
  (if (null bindings)
      (%async-cps-seq body k)
      (multiple-value-bind (var init) (%async-binding-parts (car bindings))
        (if (%async-needs-cps-p init)
            ;; Async init (await / unwind-protect / handler-bind / nested let* ...):
            ;; compute it, bind VAR to its primary value (&rest absorbs any extra,
            ;; like an ordinary LET binding does), then continue with the rest.
            (let ((mvr (gensym "MVR")))
              (%async-cps init `(lambda (,var &rest ,mvr)
                                  (declare (ignore ,mvr))
                                  ,@(%async-decls-for decls var)
                                  ,(%async-cps-let* (cdr bindings) body k decls))))
            ;; Synchronous binding.
            `(let ((,var ,init))
               ,@(%async-decls-for decls var)
               ,(%async-cps-let* (cdr bindings) body k decls))))))

(defun %async-cps-let (bindings body k)
  (multiple-value-bind (decls forms) (%async-split-decls body)
    (if (some (lambda (b) (%async-needs-cps-p (nth-value 1 (%async-binding-parts b)))) bindings)
        ;; An await in a binding: the inits run in order into temporaries, which
        ;; then bind the variables all at once, as LET does.
        (let ((temps (mapcar (lambda (b) (declare (ignore b)) (gensym "INIT")) bindings)))
          (%async-cps-let*
           (mapcar (lambda (tmp b) (list tmp (nth-value 1 (%async-binding-parts b))))
                   temps bindings)
           `((let ,(mapcar (lambda (tmp b) (list (%async-binding-parts b) tmp)) temps bindings)
               ,@decls
               ,@forms))
           k nil))
        `(let ,bindings ,@decls ,(%async-cps-seq forms k)))))

;;; Register under the DOTCL-package symbols so user code (dotcl:async /
;;; dotcl:await) hits the same key. Under host SBCL (cross-compile) DOTCL is
;;; absent, so fall back to compiler-local symbols: harmless because no
;;; cross-compiled source uses async.
(let ((async-key (if (find-package "DOTCL") (intern "ASYNC" "DOTCL") 'async))
      (await-key (if (find-package "DOTCL") (intern "AWAIT" "DOTCL") 'await)))
  (setf (gethash async-key *macros*)
        (lambda (form)
          (let ((v (gensym "AV")))
            (%async-cps-seq (cdr form)
                            (%async-terminal-k)))))
  (setf (gethash await-key *macros*)
        (lambda (form)
          (error "DOTCL:AWAIT used outside (DOTCL:ASYNC ...) or in an unsupported position: ~S"
                 form)))
  (when (find-package "DOTCL")
    (export (list async-key await-key) "DOTCL")))

;;; --- typecase ---
(setf (gethash 'typecase *macros*)
      (lambda (form)
        ;; (typecase keyform (type1 body1...) (type2 body2...) ...)
        (let ((key-var (gensym "TC"))
              (clauses (cddr form)))
          `(let ((,key-var ,(cadr form)))
             (cond
               ,@(mapcar
                  (lambda (clause)
                    (let ((type (car clause))
                          (body (cdr clause)))
                      (let ((result (if (null body) '(nil) body)))
                        (cond
                          ((member type '(t otherwise) :test #'eq)
                           `(t ,@result))
                          (t
                           ;; type may be a class object (from #.) or a type symbol
                           `((typep ,key-var ',type) ,@result))))))
                  clauses))))))

;;; --- etypecase ---
(setf (gethash 'etypecase *macros*)
      (lambda (form)
        ;; (etypecase keyform (type1 body1...) ...)
        ;; Like typecase but signals type-error if no clause matches
        (let ((key-var (gensym "ETC"))
              (clauses (cddr form)))
          (let ((all-types (mapcar #'car clauses)))
            `(let ((,key-var ,(cadr form)))
               (cond
                 ,@(mapcar
                    (lambda (clause)
                      (let ((type (car clause))
                            (body (cdr clause)))
                        (let ((result (if (null body) '(nil) body)))
                          `((typep ,key-var ',type) ,@result))))
                    clauses)
                 (t (error 'type-error :datum ,key-var
                           :expected-type '(or ,@all-types)))))))))

;;; --- ctypecase ---
(setf (gethash 'ctypecase *macros*)
      (lambda (form)
        ;; Correctable typecase: signals type-error with STORE-VALUE restart
        (%check-keyplace form)
        (let ((key-var (gensym "CTC"))
              (keyform (cadr form))
              (clauses (cddr form)))
          (multiple-value-bind (temps vals stores setter getter)
              (%get-keyplace-expansion keyform)
            (let ((all-types (mapcar #'car clauses)))
              `(let* (,@(mapcar #'list temps vals)
                      (,key-var ,getter))
                 (loop
                   (cond
                     ,@(mapcar
                        (lambda (clause)
                          (let ((type (car clause))
                                (body (cdr clause)))
                            `((typep ,key-var ',type) (return (progn ,@body)))))
                        clauses)
                     (t (restart-case
                          (error 'type-error :datum ,key-var
                                 :expected-type '(or ,@all-types))
                          (store-value (new-val)
                            :report "Supply a new value"
                            (setf ,key-var new-val)
                            (multiple-value-bind ,stores ,key-var
                              ,setter))))))))))))

;;; cerror is a function, not a macro (registered in Startup.cs)

;;; --- with-simple-restart ---
(setf (gethash 'with-simple-restart *macros*)
      (lambda (form)
        ;; (with-simple-restart (name format-control format-argument*) body...)
        ;; -> (restart-case (progn body...)
        ;;      (name () :report (lambda (s) (format s control args...))
        ;;        (values nil t)))
        ;; The format control and arguments are the restart's report (CLHS).
        (let* ((restart-spec (cadr form))
               (name (car restart-spec))
               (control (cadr restart-spec))
               (fargs (cddr restart-spec))
               (body (cddr form))
               (s (gensym "STREAM")))
          `(restart-case (progn ,@body)
             (,name ()
               :report (lambda (,s) (format ,s ,control ,@fargs))
               (values nil t))))))

;;; --- with-condition-restarts ---
(setf (gethash 'with-condition-restarts *macros*)
      (lambda (form)
        ;; (with-condition-restarts condition-form restarts-form body...)
        (let ((condition-form (cadr form))
              (restarts-form (caddr form))
              (body (cdddr form)))
          `(let ((%wcr-condition ,condition-form)
                 (%wcr-restarts ,restarts-form))
             (%associate-condition-restarts %wcr-condition %wcr-restarts)
             (unwind-protect
                 (progn ,@body)
               (%disassociate-condition-restarts %wcr-condition %wcr-restarts))))))

;;; --- ignore-errors ---
;;; --- formatter ---
;;; FORMATTER is a macro (CLHS): it has no function definition of its own, so (function
;;; formatter) is an error. The work is done by the function %FORMATTER.
(setf (gethash 'formatter *macros*)
      (lambda (form)
        (unless (and (consp (cdr form)) (null (cddr form)))
          (error 'program-error :format-control "FORMATTER: wrong number of arguments in ~S"
                                :format-arguments (list form)))
        `(%formatter ,(cadr form))))

(setf (gethash 'ignore-errors *macros*)
      (lambda (form)
        ;; (ignore-errors body...) -> (handler-case (progn body...) (error (c) (values nil c)))
        `(handler-case (progn ,@(cdr form))
           (error (c) (values nil c)))))

;;; --- check-type ---
;;; The failure arm is a call, so PLACE is only read and assigned here: no
;;; closure captures it on the path that passes.
(setf (gethash 'check-type *macros*)
      (lambda (form)
        (let ((place (cadr form))
              (type (caddr form))
              (type-string (cadddr form))
              (tag (gensym "CHECK-TYPE-"))
              (blk (gensym "CHECK-TYPE-")))
          (if (or (and (atom place) (not (symbolp place)))
                  (keywordp place) (null place) (eq place t)
                  (and (consp place) (eq (car place) 'quote)))
              ;; A constant is no place: there is nothing to store a corrected value into, so
              ;; the failure is the plain TYPE-ERROR, not a STORE-VALUE restart around a SETF
              ;; of the constant (which would not even macroexpand).
              `(progn
                 (unless (typep ,place ',type)
                   (error 'simple-type-error
                          :datum ,place :expected-type ',type
                          :format-control "The value ~S is not ~:[of type ~S~;~:*~A~]"
                          :format-arguments (list ,place ,type-string ',type)))
                 nil)
              `(block ,blk
                 (tagbody ,tag
                   (when (typep ,place ',type) (return-from ,blk nil))
                   (setf ,place (%check-type-store ',place ,place ',type ,type-string))
                   (go ,tag)))))))

;;; --- defstruct ---
;; find-defstruct-option: look up an option keyword in defstruct options list.
;; Options can be bare keywords (:constructor) or lists ((:constructor name)).
;; Returns:
;;   nil      - option not present
;;   :bare    - bare keyword or list with no args: :constructor or (:constructor)
;;   the list - option with args: (:constructor name)
(defun find-defstruct-option (key options)
  (let ((result nil))
    (dolist (opt options)
      (cond
        ((and (symbolp opt) (eq opt key))
         (setf result :bare)
         (return))
        ((and (consp opt) (eq (car opt) key))
         (if (null (cdr opt))
             (setf result :bare)
             (setf result opt))
         (return))))
    result))

;; find-all-defstruct-options: find ALL occurrences of an option keyword.
;; Returns a list of results, each being :bare or the option list.
(defun find-all-defstruct-options (key options)
  (let ((results nil))
    (dolist (opt options)
      (cond
        ((and (symbolp opt) (eq opt key))
         (push :bare results))
        ((and (consp opt) (eq (car opt) key))
         (if (null (cdr opt))
             (push :bare results)
             (push opt results)))))
    (nreverse results)))

;; Parse a BOA lambda list into components.
;; Returns (required optional rest-var key allow-other-keys aux)
;; where optional is list of (name default), key is list of (name default),
;; aux is list of (name value).
(defun parse-boa-lambda-list (lambda-list)
  (let ((required nil) (optional nil) (rest-var nil) (key-params nil)
        (allow-other-keys nil) (aux nil) (state :required))
    (dolist (item lambda-list)
      (cond
        ((eq item '&optional) (setf state :optional))
        ((eq item '&rest) (setf state :rest))
        ((eq item '&key) (setf state :key))
        ((eq item '&allow-other-keys) (setf allow-other-keys t))
        ((eq item '&aux) (setf state :aux))
        (t (case state
             (:required (push item required))
             (:optional (if (consp item)
                            (push (list (car item) (cadr item)) optional)
                            (push (list item nil) optional)))
             (:rest (setf rest-var item))
             (:key (if (consp item)
                       (push (list (car item) (cadr item) (caddr item)) key-params)
                       (push (list item nil) key-params)))
             (:aux (if (consp item)
                       (push (list (car item) (cadr item)) aux)
                       (push (list item nil) aux)))))))
    (list (nreverse required) (nreverse optional) rest-var
          (nreverse key-params) allow-other-keys (nreverse aux))))

;; The values are computed first, in order, as (LIST ...) computes them; then the
;; vector is made and filled.
(defvar *struct-padding-form* (gensym "STRUCT-PADDING")
  "Marks a representation position skipped by :INITIAL-OFFSET in a constructor.")

(defun %typed-vector-struct-form (elem-type elems)
  "The new vector of a (:TYPE (VECTOR ELEM-TYPE)) structure constructor holding ELEMS."
  (let* ((positions (loop for elem in elems for i from 0
                          unless (eq elem *struct-padding-form*) collect i))
         (forms (loop for elem in elems
                      unless (eq elem *struct-padding-form*) collect elem))
         (temps (loop repeat (length forms) collect (gensym "E")))
         (v (gensym "V")))
    `(let* (,@(mapcar #'list temps forms)
            (,v (make-array ,(length elems) :element-type ',elem-type)))
       ,@(loop for tmp in temps for i in positions collect `(setf (aref ,v ,i) ,tmp))
       ,v)))

;; Generate a BOA constructor defun.
;; boa-lambda-list is the raw lambda list from (:constructor name (params...))
;; slots is list of (slot-name default-value)
;; struct-name is the struct type name
(defun %boa-checked-body (slots slot-values struct-name builder)
  "The body of a BOA constructor of a :TYPE structure: each initial value checked against
   the slot's declared type, as a standard structure does. A value that is a form is
   evaluated once, into a variable the check and the store both read. BUILDER makes the
   constructing form from the (possibly replaced) values."
  (let* ((binds '())
         (vals (mapcar (lambda (s v)
                         (if (and (getf (cddr s) :type) (not (symbolp v)) (not (constantp v)))
                             (let ((g (gensym (symbol-name (car s)))))
                               (push (list g v) binds)
                               g)
                             v))
                       slots slot-values))
         (form (%with-slot-checks
                (mapcar (lambda (s v) (%slot-check-stmt v s struct-name)) slots vals)
                (funcall builder vals))))
    (if binds `(let* ,(nreverse binds) ,form) form)))

(defun generate-boa-constructor (ctor-name boa-lambda-list slots struct-name
                                  &optional type-option named-p initial-offset)
  (let* ((parsed (parse-boa-lambda-list boa-lambda-list))
         (required (car parsed))
         (optional (cadr parsed))
         (rest-var (caddr parsed))
         (key-params (cadddr parsed))
         ;; allow-other-keys is (car (cddddr parsed))
         (aux (cadr (cddddr parsed)))
         ;; Collect all param names mentioned in the lambda list
         (all-param-names (append required
                                  (mapcar #'car optional)
                                  (when rest-var (list rest-var))
                                  (mapcar (lambda (kp)
                                            (let ((spec (car kp)))
                                              (if (consp spec) (cadr spec) spec)))
                                          key-params)
                                  (remove nil (mapcar #'caddr key-params))
                                  (mapcar #'car aux)))
         ;; Build the actual defun lambda list.
         ;; For &optional and &key params that have no explicit default in the BOA list,
         ;; use the slot's defstruct default.
         (defun-lambda-list
           (let ((result nil) (state :required))
             (dolist (item boa-lambda-list)
               (cond
                 ((eq item '&optional) (setf state :optional) (push item result))
                 ((eq item '&rest) (setf state :rest) (push item result))
                 ((eq item '&key) (setf state :key) (push item result))
                 ((eq item '&allow-other-keys) (push item result))
                 ((eq item '&aux) (setf state :aux) (push item result))
                 (t (case state
                      (:required (push item result))
                      (:optional
                       (if (consp item)
                           (push item result)
                           ;; bare optional param - use slot default
                           (let ((slot (assoc item slots)))
                             (if (and slot (cadr slot))
                                 (push (list item (cadr slot)) result)
                                 (push item result)))))
                      (:rest (push item result))
                      (:key
                       (if (consp item)
                           (push item result)
                           ;; bare key param - use slot default
                           (let ((slot (assoc item slots)))
                             (if (and slot (cadr slot))
                                 (push (list item (cadr slot)) result)
                                 (push item result)))))
                      (:aux
                       (if (consp item)
                           (push item result)
                           ;; bare aux param - use slot default
                           (let ((slot (assoc item slots)))
                             (if (and slot (cadr slot))
                                 (push (list item (cadr slot)) result)
                                 (push item result)))))))))
             (nreverse result)))
         ;; Build constructor args in slot definition order
         (slot-values
           (mapcar (lambda (s)
                     (let ((slot-name (car s))
                           (slot-default (cadr s)))
                       (if (member slot-name all-param-names)
                           slot-name
                           slot-default)))
                   slots))
         (ioffset (or initial-offset 0))
         ;; Build the constructor body based on type
         (body
           (cond
             ((null type-option)
              ;; Standard struct. Each initial value is checked against the
              ;; slot's declared type, the same check a later store gets. An
              ;; initform (a slot the lambda list does not name) is evaluated
              ;; once, into a variable the check and the store both read.
              (let* ((binds '())
                     (vals (mapcar (lambda (s v)
                                     (if (and (getf (cddr s) :type)
                                              (not (symbolp v)) (not (constantp v)))
                                         (let ((g (gensym (symbol-name (car s)))))
                                           (push (list g v) binds)
                                           g)
                                         v))
                                   slots slot-values))
                     (form (%with-slot-checks
                            (mapcar (lambda (s v) (%slot-check-stmt v s struct-name))
                                    slots vals)
                            `(%make-struct (quote ,struct-name) ,@vals))))
                (if binds `(let* ,(nreverse binds) ,form) form)))
             ((eq type-option 'list)
              ;; List-based typed struct
              (%boa-checked-body slots slot-values struct-name
                                 (lambda (vals)
                                   `(list ,@(make-list ioffset :initial-element nil)
                                          ,@(when named-p (list `',struct-name))
                                          ,@vals))))
             (t
              ;; Vector-based typed struct
              (let ((elem-type (when (and (consp type-option) (consp (cdr type-option)))
                                 (cadr type-option))))
                (%boa-checked-body
                 slots slot-values struct-name
                 (lambda (vals)
                   (let ((all-elems `(,@(make-list ioffset
                                                   :initial-element
                                                   (if elem-type *struct-padding-form* nil))
                                      ,@(when named-p (list `',struct-name))
                                      ,@vals)))
                     (if elem-type
                         (%typed-vector-struct-form elem-type all-elems)
                         `(vector ,@all-elems))))))))))
    `(defun ,ctor-name ,defun-lambda-list
       ,body)))

(defun %defstruct-diagnose (control &rest args)
  "A DEFSTRUCT form CLHS makes an error: PROGRAM-ERROR, or, with DOTCL_DEFSTRUCT_CHECK=warn
   in the environment, only a line on *ERROR-OUTPUT* (to find out which code relies on it)."
  (let* ((getenv (and (find-package "DOTCL") (find-symbol "GETENV" "DOTCL")))
         (mode (and getenv (fboundp getenv) (funcall getenv "DOTCL_DEFSTRUCT_CHECK"))))
    (if (and (stringp mode) (string= mode "warn"))
        (format *error-output* "~&;; DEFSTRUCT-CHECK: ~?~%" control args)
        (error 'program-error :format-control control :format-arguments args))))

(defun %defstruct-check-slot-names (name own-slots inherited-slots &optional overrides)
  "CLHS 3.4.5 / DEFSTRUCT: slot names are distinct, including in :INCLUDE overrides."
  (let ((seen '())
        (overridden '()))
    (dolist (override overrides)
      (let ((n (symbol-name (if (consp override) (car override) override))))
        (when (member n overridden :test #'string=)
          (%defstruct-diagnose "DEFSTRUCT ~S: the slot name ~A is used more than once (an :INCLUDE override names it twice)"
                               name n))
        (push n overridden)))
    (dolist (s inherited-slots) (push (symbol-name (car s)) seen))
    (dolist (s own-slots)
      (let ((n (symbol-name (car s))))
        (when (member n seen :test #'string=)
          (%defstruct-diagnose "DEFSTRUCT ~S: the slot name ~A is used more than once (a slot cannot be defined twice or redefine an included one)"
                               name n))
        (push n seen)))))

(defun %defstruct-check-options (name all-ctors &optional options type-raw)
  "DEFSTRUCT option combinations that are errors (SBCL), found before the expansion."
  ;; Only one :include; :initial-offset only with :type; no print option with :type;
  ;; and :type must be LIST, VECTOR or (VECTOR element-type).
  (when (cdr (find-all-defstruct-options :include options))
    (%defstruct-diagnose "DEFSTRUCT ~S: more than one :INCLUDE option" name))
  ;; Every option other than :CONSTRUCTOR may be given once.
  (dolist (key '(:conc-name :copier :predicate :type :named :initial-offset :print-function :print-object))
    (when (cdr (find-all-defstruct-options key options))
      (%defstruct-diagnose "DEFSTRUCT ~S: more than one ~S option" name key)))
  (when (and (find-defstruct-option :initial-offset options) (not type-raw))
    (%defstruct-diagnose "DEFSTRUCT ~S: :INITIAL-OFFSET requires a :TYPE option" name))
  (when (and type-raw (or (find-defstruct-option :print-function options)
                          (find-defstruct-option :print-object options)))
    (%defstruct-diagnose "DEFSTRUCT ~S: a :PRINT-FUNCTION or :PRINT-OBJECT option cannot be used with :TYPE" name))
  (when (and type-raw (not (eq type-raw :bare)))
    (let ((tval (cadr type-raw)))
      (unless (or (eq tval 'list) (eq tval 'vector)
                  (and (consp tval) (eq (car tval) 'vector)))
        (%defstruct-diagnose "DEFSTRUCT ~S: the :TYPE ~S must be LIST, VECTOR or (VECTOR element-type)" name tval))))
  ;; (:constructor nil) says there is no constructor; another :constructor beside it
  ;; contradicts that.
  (when (and (some (lambda (c) (and (consp c) (null (cadr c)))) all-ctors)
             (some (lambda (c) (or (eq c :bare) (and (consp c) (cadr c)))) all-ctors))
    (%defstruct-diagnose "DEFSTRUCT ~S: (:CONSTRUCTOR NIL) cannot be combined with another :CONSTRUCTOR option"
                         name)))

;;; The shape of a DEFSTRUCT form: the name-and-options, and the slot descriptions.
(defun %defstruct-check-shape (form)
  "DEFSTRUCT forms that are malformed in shape: a name that is not a symbol or (symbol option*),
   an unknown option, an option with the wrong number or kind of arguments, and a slot description
   that is not SYMBOL or (SYMBOL [DEFAULT [:TYPE type] [:READ-ONLY flag]])."
  (flet ((bad (control &rest args)
           (apply #'%defstruct-diagnose (concatenate 'string "DEFSTRUCT: " control) args)))
    (unless (and (consp (cdr form)) (null (cdr (last form)))) (bad "malformed form ~S" form))
    (let* ((spec (cadr form))
           (name (if (consp spec) (car spec) spec))
           (options (and (consp spec) (cdr spec))))
      (unless (and name (symbolp name)) (bad "the structure name must be a symbol: ~S" name))
      ;; A COMMON-LISP symbol names a built-in class; defining a structure over it fails
      ;; only after the type tables have been changed, which leaves (typep 5 'integer) false.
      (when (eq (symbol-package name) (find-package "COMMON-LISP"))
        (bad "the structure name ~S is a COMMON-LISP symbol and cannot be redefined" name))
      (unless (and (listp options) (null (cdr (last options)))) (bad "malformed options ~S" options))
      (dolist (opt options)
        (let* ((key (if (consp opt) (car opt) opt))
               (args (if (consp opt) (cdr opt) nil))
               (n (length args)))
          (unless (and (symbolp key) (or (symbolp opt) (null (cdr (last opt)))))
            (bad "malformed option ~S" opt))
          (case key
            (:conc-name (unless (and (<= n 1) (or (null args) (null (car args)) (symbolp (car args)) (stringp (car args)) (characterp (car args))))
                          (bad "malformed :CONC-NAME option ~S" opt)))
            (:constructor (unless (and (<= n 2) (or (null args) (symbolp (car args)))
                                       (or (< n 2) (listp (cadr args))))
                            (bad "malformed :CONSTRUCTOR option ~S" opt)))
            ((:copier :predicate) (unless (and (<= n 1) (or (null args) (symbolp (car args))))
                                    (bad "malformed ~S option ~S" key opt)))
            (:include (unless (and (consp args) (car args) (symbolp (car args)))
                        (bad "malformed :INCLUDE option ~S" opt)))
            ((:print-function :print-object) (unless (<= n 1) (bad "malformed ~S option ~S" key opt)))
            (:type (unless (= n 1) (bad "malformed :TYPE option ~S" opt)))
            (:named (unless (= n 0) (bad "malformed :NAMED option ~S" opt)))
            (:initial-offset (unless (and (= n 1) (integerp (car args)) (>= (car args) 0))
                               (bad "malformed :INITIAL-OFFSET option ~S" opt)))
            (t (bad "unknown option ~S" opt)))))
      (let ((slots (cddr form)))
        (when (and slots (stringp (car slots))) (setf slots (cdr slots)))
        (dolist (slot slots)
          (cond ((symbolp slot))
                ((and (consp slot) (symbolp (car slot)) (null (cdr (last slot)))
                      (or (null (cdr slot)) (evenp (length (cddr slot))))
                      (do ((p (cddr slot) (cddr p))) ((null p) t)
                        (unless (member (car p) '(:type :read-only)) (return nil)))))
                (t (bad "malformed slot description ~S" slot))))))))

(setf (gethash 'defstruct *macros*)
      (lambda (form)
        (%defstruct-check-shape form)
        ;; (defstruct name slot1 (slot2 default2) ...)
        ;; name can be a symbol or (name options...) with various option forms
        (let* ((name-spec (cadr form))
               (name (if (consp name-spec) (car name-spec) name-spec))
               (name-str (symbol-name name))
               ;; Parse options from (name (:conc-name prefix) (:constructor name) ...)
               ;; Options can be bare keywords or lists
               (options (when (consp name-spec) (cdr name-spec)))
               (conc-raw (find-defstruct-option :conc-name options))
               (ctor-raw (find-defstruct-option :constructor options))
               (all-ctors (find-all-defstruct-options :constructor options))
               (copier-raw (find-defstruct-option :copier options))
               (pred-raw (find-defstruct-option :predicate options))
               (include-raw (find-defstruct-option :include options))
               (type-raw (find-defstruct-option :type options))
               (named-raw (find-defstruct-option :named options))
               (offset-raw (find-defstruct-option :initial-offset options))
               (print-fn-raw (find-defstruct-option :print-function options))
               (print-obj-raw (find-defstruct-option :print-object options))
               ;; Parse :type option
               ;; (:type list) -> LIST, (:type vector) -> VECTOR, (:type (vector bit)) -> (VECTOR BIT)
               (type-option (when type-raw
                              (if (eq type-raw :bare) nil
                                  (let ((tval (cadr type-raw)))
                                    (cond ((eq tval 'list) 'list)
                                          ((eq tval 'vector) 'vector)
                                          ((and (consp tval) (eq (car tval) 'vector)) tval)
                                          (t nil))))))
               (named-p (not (null named-raw)))
               (initial-offset (if (and offset-raw (not (eq offset-raw :bare)))
                                   (cadr offset-raw)
                                   0))
               ;; Base offset for slot indices: initial-offset + 1 if named
               (base-offset (+ (or initial-offset 0) (if named-p 1 0)))
               (raw-slots-with-doc (cddr form))
               ;; Filter out documentation string (first element if it's a string)
               (struct-doc (when (and raw-slots-with-doc
                                      (stringp (car raw-slots-with-doc)))
                             (car raw-slots-with-doc)))
               (raw-slots (if struct-doc
                              (cdr raw-slots-with-doc)
                              raw-slots-with-doc))
               ;; Parse slots: each is either symbol or (symbol default :key val ...)
               ;; Result: (name default :read-only ro-flag :type type-or-nil)
               ;;
               ;; :TYPE used to be dropped here, which meant the declared type of
               ;; a slot existed nowhere after macroexpansion: not checked on a
               ;; store, and not available to the compiler as a fact about the
               ;; slot's contents. Recording it is what lets both happen.
               (slots (mapcar (lambda (s)
                                (if (consp s)
                                    (list (car s) (cadr s)
                                          :read-only (getf (cddr s) :read-only)
                                          :type (%normalize-slot-integer-type (getf (cddr s) :type)))
                                    (list s nil :read-only nil :type nil)))
                              raw-slots))
               ;; Parse :include option for struct inheritance
               (include-name (when (and include-raw (not (eq include-raw :bare)))
                               (cadr include-raw)))
               (include-overrides (when include-name
                                    (cddr include-raw)))
               (include-info (when include-name
                               (or (gethash include-name *struct-info*)
                                   ;; An included structure that is not known at all is an
                                   ;; error (CLHS 3.4.? / SBCL): not a silent no-parent struct.
                                   (unless (ignore-errors (find-class include-name nil))
                                     (error "DEFSTRUCT ~S: the included structure ~S is not defined."
                                            name include-name)))))
               (include-parent-conc-prefix (when include-info
                                             (getf include-info :conc-prefix)))
               ;; Parent slots from :include, with overrides applied
               (include-slots
                 (when include-info
                   (let ((parent-type (getf include-info :type-option)))
                     (when (and type-option (null parent-type))
                       (error "DEFSTRUCT ~S: the structure has a :TYPE option but :INCLUDE ~S does not."
                              name include-name))
                     ;; A list structure cannot include a vector one, nor the reverse.
                     (when (and type-option parent-type
                                (not (eq (eq type-option 'list) (eq parent-type 'list))))
                       (%defstruct-diagnose "DEFSTRUCT ~S: its :TYPE ~S differs from the :TYPE ~S of the included ~S"
                                            name type-option parent-type include-name))
                     (when (and (null type-option) parent-type)
                       (error "DEFSTRUCT ~S: :INCLUDE ~S has a :TYPE option; the including structure must have one too."
                              name include-name)))
                   (let ((parent-slots (mapcar #'copy-list (getf include-info :slots))))
                     ;; Apply overrides from (:include parent (slot1 new-default) ...)
                     (dolist (override include-overrides)
                       (let* ((oname (if (consp override) (car override) override))
                              (entry (find (symbol-name oname) parent-slots
                                           :key (lambda (ps) (symbol-name (car ps)))
                                           :test #'string=)))
                         (unless entry
                           (%defstruct-diagnose "DEFSTRUCT ~S: (:INCLUDE ~S) overrides the slot ~S, which ~S does not have"
                                                name include-name oname include-name))
                         (when entry
                           (setf (cadr entry) (if (consp override) (cadr override) nil))
                           (when (consp override)
                             (let ((options (cddr override))
                                   (read-only-supplied (member :read-only (cddr override)))
                                   (type-supplied (member :type (cddr override))))
                               (when (and (getf (cddr entry) :read-only)
                                          read-only-supplied
                                          (null (getf options :read-only)))
                                 (error "DEFSTRUCT ~S: slot ~S is read-only in the included structure and cannot be made writable."
                                        name oname))
                               (when read-only-supplied
                                 (setf (getf (cddr entry) :read-only)
                                       (getf options :read-only)))
                               (when type-supplied
                                 (setf (getf (cddr entry) :type)
                                       (getf options :type))))))))
                     parent-slots)))
               ;; For typed structs with :include, retrieve parent's layout info
               (parent-type-option (when include-info
                                     (getf include-info :type-option)))
               (parent-named-p (when include-info
                                 (getf include-info :named-p)))
               (parent-initial-offset (when include-info
                                        (getf include-info :initial-offset)))
               (parent-base-offset (when include-info
                                     (getf include-info :base-offset)))
               ;; All slots = inherited + own
               (slot-names-checked (%defstruct-check-slot-names name slots include-slots include-overrides))
               (options-checked (%defstruct-check-options name all-ctors options type-raw))
               (all-slots (append (or include-slots nil) slots))
               (n-slots (length all-slots))
               ;; For typed structs with :include, recalculate effective base-offset
               ;; and compute per-slot accessor indices
               ;; Parent occupies: [parent-base-offset ... parent-base-offset + parent-slot-count - 1]
               ;; Child's additional padding: initial-offset positions
               ;; Child's named tag: 1 position if named-p
               ;; Child's slots start after all of the above
               (n-include-slots (length (or include-slots nil)))
               (typed-include-p (and type-option include-name include-info parent-base-offset))
               ;; For typed struct with :include, the child's own slots start at:
               ;; parent-base-offset + parent-slot-count + child-initial-offset + child-named-p
               (child-slot-start (if typed-include-p
                                     (+ parent-base-offset n-include-slots
                                        (or initial-offset 0)
                                        (if named-p 1 0))
                                     nil))
               ;; For typed structs with :include, retrieve the parent's ctor-layout
               ;; which is the full constructor body elements for the parent
               (parent-ctor-layout (when include-info
                                     (getf include-info :ctor-layout)))
               ;; Compute the full constructor body layout for typed structs
               ;; This is a list of elements that go into (list ...) or (vector ...)
               ;; Each element is either: nil (padding), (:name SYM) (named tag), (:slot SYM) (slot var)
               (ctor-layout
                 (when type-option
                   (if typed-include-p
                       ;; With :include: parent's full layout + child's padding + child's name + child's slots
                       (append (or parent-ctor-layout nil)
                               (make-list (or initial-offset 0) :initial-element nil)
                               (when named-p (list (list :name name)))
                               (mapcar (lambda (s) (list :slot (car s))) slots))
                       ;; Without :include: simple layout
                       (append (make-list (or initial-offset 0) :initial-element nil)
                               (when named-p (list (list :name name)))
                               (mapcar (lambda (s) (list :slot (car s))) slots)))))
               ;; Pre-compute index for each slot in all-slots
               (slot-indices (if typed-include-p
                                 ;; Use ctor-layout to find indices of all slots
                                 (let ((indices nil))
                                   (loop for elem in ctor-layout
                                         for pos from 0
                                         when (and (consp elem) (eq (car elem) :slot))
                                         do (push pos indices))
                                   (nreverse indices))
                                 ;; Non-include or non-typed: simple offset
                                 (loop for i from 0 below (length all-slots)
                                       collect (+ i base-offset))))
               ;; What a slot index of this structure means right now. Bumped
               ;; only by a DEFSTRUCT that moves or retypes a slot, so a call
               ;; site compiled against an older one is recognised rather than
               ;; left reading the position that slot used to occupy. A :TYPE
               ;; structure (a list or a vector) addresses its slots with NTH
               ;; and AREF instead of an index into a LispStruct, so it neither
               ;; needs nor gets a version.
               (struct-version (if type-option
                                   0
                                   (%struct-layout-version
                                    name (%struct-layout-signature all-slots))))
               ;; Generate accessor/constructor/predicate/copy names
               ;; conc-name: not present -> "NAME-", :bare or (:conc-name nil) -> "",
               ;;            (:conc-name prefix) -> use prefix
               (conc-prefix (cond
                              ((null conc-raw)
                               (concatenate 'string name-str "-"))
                              ((eq conc-raw :bare) "")
                              (t (let ((v (cadr conc-raw)))
                                   (cond ((null v) "")
                                         ((stringp v) v)
                                         ((characterp v) (string v))
                                         (t (symbol-name v)))))))
               ;; CLHS: with no :conc-name argument (or NIL) the accessor IS the
               ;; slot symbol: same package. An explicitly supplied prefix is
               ;; concatenated and INTERNed in *PACKAGE*, and that stays true for
               ;; the empty string: (:conc-name "") on a slot named
               ;; other-pkg::a36 defines the accessor A36 in the reading package,
               ;; not other-pkg::a36 (ansi-test structures-02 spells this out).
               (conc-same-symbol-p (or (eq conc-raw :bare)
                                       (and (consp conc-raw) (null (cadr conc-raw)))))
               ;; Constructor processing: generate list of constructor forms
               ;; Each entry is either:
               ;;   (:keyword name) - standard &key constructor
               ;;   (:boa name lambda-list) - BOA constructor
               ;;   nil - suppressed
               ;; Note: make-name kept for backward compat but constructors
               ;; are now generated from constructor-specs below
               (make-name nil)  ; will be set below, not used for generation
               (constructor-specs
                 (if (null all-ctors)
                     ;; No :constructor option -> default keyword constructor
                     (list (list :keyword (intern (concatenate 'string "MAKE-" name-str))))
                     ;; Process each :constructor option
                     (let ((specs nil))
                       (dolist (c all-ctors)
                         (cond
                           ;; :bare = (:constructor) -> default keyword constructor
                           ((eq c :bare)
                            (push (list :keyword (intern (concatenate 'string "MAKE-" name-str))) specs))
                           ;; (:constructor nil) -> suppress
                           ((null (cadr c))
                            (push nil specs))
                           ;; (:constructor name) with no lambda list -> keyword constructor
                           ((null (cddr c))
                            (push (list :keyword (cadr c)) specs))
                           ;; (:constructor name lambda-list) -> BOA
                           (t
                            (push (list :boa (cadr c) (caddr c)) specs))))
                       (nreverse specs))))
               (standard-keyword-ctor
                 (loop for spec in constructor-specs
                       when (and spec (eq (car spec) :keyword))
                         return (cadr spec)))
               ;; copier: not present or :bare -> default, (:copier nil) -> no copier,
               ;;         (:copier name) -> custom name
               (copy-name (cond
                            ((null copier-raw)
                             (intern (concatenate 'string "COPY-" name-str)))
                            ((eq copier-raw :bare)
                             (intern (concatenate 'string "COPY-" name-str)))
                            ((null (cadr copier-raw)) nil)
                            (t (cadr copier-raw))))
               ;; predicate: not present or :bare -> default, (:predicate nil) -> no pred,
               ;;            (:predicate name) -> custom name
               (pred-name (cond
                            ((null pred-raw)
                             (intern (concatenate 'string name-str "-P")))
                            ((eq pred-raw :bare)
                             (intern (concatenate 'string name-str "-P")))
                            ((null (cadr pred-raw)) nil)
                            (t (cadr pred-raw))))
               ;; Accessor names for inherited slots use CHILD's conc-prefix
               ;; (parent already defined its own accessors)
               (include-accessor-names
                 (when include-slots
                   (mapcar (lambda (s)
                             (if conc-same-symbol-p
                                 (car s)
                                 (intern (concatenate 'string conc-prefix
                                                      (symbol-name (car s))))))
                           include-slots)))
               ;; Accessor names for own slots use this struct's conc-prefix
               (own-accessor-names (mapcar (lambda (s)
                                             (if conc-same-symbol-p
                                                 (car s)
                                                 (intern (concatenate 'string conc-prefix
                                                                      (symbol-name (car s))))))
                                           slots))
               ;; All accessor names in order (inherited first, then own)
               (accessor-names (append (or include-accessor-names nil) own-accessor-names))
               ;; A call of a slot accessor takes the one structure: it is checked as a call of a DEFUN is.
               (_accessors-registered
                 (unless *cross-compiling*
                   (dolist (acc accessor-names)
                     (when (and acc (symbolp acc))
                       (setf (gethash acc *defun-arities*) (cons 1 1))))))
               ;; An inherited slot whose accessor name is already an ancestor's
               ;; accessor of that slot keeps the ancestor's definition, as in
               ;; SBCL; redefining it would reject the ancestor's other children.
               (inherited-accessor-p
                 (loop for acc in accessor-names
                       for s in all-slots
                       for i from 0
                       collect (and (null type-option)
                                    (< i n-include-slots)
                                    (loop for anc = include-name
                                            then (getf info :parent)
                                          for info = (and anc (gethash anc *struct-info*))
                                          while info
                                          thereis (let ((p (position (car s) (getf info :slots)
                                                                     :key #'car)))
                                                    (and p (eq acc (nth p (getf info :accessors)))))))))
               ;; A slot named P under the default conc-name gives an accessor with
               ;; the same name as the default predicate. ANSI does not say which
               ;; wins; SBCL keeps the accessor and warns, so we do the same.
               ;; Suppressing the predicate rather than defining it first also keeps
               ;; the compiler and the interpreter in step: a compiled call site
               ;; inlines the accessor from *STRUCT-ACCESSORS*, so a surviving
               ;; predicate DEFUN would be what an interpreted call reached instead,
               ;; and the two builds would disagree about what (FOO-P x) means.
               (effective-pred-name
                 (cond ((and pred-name (member pred-name accessor-names))
                        (warn "DEFSTRUCT ~S: accessor ~S has the same name as the structure predicate. ANSI does not specify which one wins; the accessor does here, as in SBCL. Give the predicate its own name with (:predicate NAME) to remove the ambiguity."
                              name pred-name)
                        nil)
                       (t pred-name))))
          ;; Error: :predicate with :type (without :named) is invalid per CLHS
          (when (and type-option pred-raw pred-name (not named-p))
            (error "~A is an invalid DEFSTRUCT option for a typed structure." :predicate))
          ;; CLHS DEFSTRUCT: only one of :PRINT-OBJECT and :PRINT-FUNCTION.
          (when (and print-fn-raw (not (eq print-fn-raw :bare))
                     print-obj-raw (not (eq print-obj-raw :bare)))
            (error "DEFSTRUCT ~S: :PRINT-OBJECT and :PRINT-FUNCTION cannot both be supplied."
                   name))
          ;; Error: :named with :type (vector element-type) where element-type
          ;; cannot hold a symbol (e.g., single-float, double-float, bit, (unsigned-byte n))
          (when (and named-p (consp type-option) (eq (car type-option) 'vector))
            (let ((et (cadr type-option)))
              (unless (or (null et) (eq et t) (ignore-errors (subtypep 'symbol et)))
                (error "DEFSTRUCT: :NAMED requires element-type to hold a symbol, but got ~S" et))))
          ;; Register the accessors (and the setf expanders of the writable
          ;; slots) as side-effect of macro expansion
          (loop for acc in accessor-names
                for idx in slot-indices
                for s in all-slots
                for i from 0
                for inherited in inherited-accessor-p
                unless (or inherited (and type-option (getf (cddr s) :read-only)))
                do (if (null type-option)
                       ;; The index a call site emits carries the layout
                       ;; version with it, so a caller compiled against an
                       ;; older definition is told so instead of reading
                       ;; whatever slot now sits at this position.
                       (%register-standard-struct-accessor
                        acc (%pack-slot-index i struct-version) s name)
                       (let ((index idx)
                             ;; The slot's declared :TYPE is checked on a store, as it is
                             ;; for a standard structure.
                             (check-stmt-fn (let ((slot s)) (lambda (tmp) (%slot-check-stmt tmp slot name)))))
                         (setf (gethash (%setf-key acc) *setf-expanders*)
                               (if (eq type-option 'list)
                                   ;; List-typed struct: use (setf (nth index obj) val)
                                   (lambda (place value)
                                     (let* ((tmp (gensym "V"))
                                            (obj-form (cadr place))
                                            (obj (if (or (symbolp obj-form) (constantp obj-form)) obj-form (gensym "O"))))
                                       `(let* (,@(unless (eq obj obj-form) `((,obj ,obj-form)))
                                               (,tmp ,value))
                                          ,@(remove nil (list (funcall check-stmt-fn tmp)))
                                          (setf (nth ,index ,obj) ,tmp)
                                          ,tmp)))
                                   ;; Vector-typed struct: use (setf (aref obj index) val)
                                   (lambda (place value)
                                     (let* ((tmp (gensym "V"))
                                            (obj-form (cadr place))
                                            (obj (if (or (symbolp obj-form) (constantp obj-form)) obj-form (gensym "O"))))
                                       `(let* (,@(unless (eq obj obj-form) `((,obj ,obj-form)))
                                               (,tmp ,value))
                                          ,@(remove nil (list (funcall check-stmt-fn tmp)))
                                          (setf (aref ,obj ,index) ,tmp)
                                          ,tmp))))))))
          ;; Store struct info for :include lookups (at macro-expansion time)
          (setf (gethash name *struct-info*)
                (list :slots (mapcar #'copy-list all-slots)
                      :parent include-name
                      :accessors accessor-names
                      :conc-prefix conc-prefix
                      :type-option type-option
                      :named-p named-p
                      :initial-offset initial-offset
                      :base-offset (if typed-include-p
                                       parent-base-offset
                                       base-offset)
                      :ctor-layout (when ctor-layout
                                     (mapcar #'identity ctor-layout))))
          `(progn
             ;; Cross-compile host mode: also register the SBCL classoid via
             ;; %DEFSTRUCT (genesis reads its layout).  Only emitted when
             ;; SB-XC:DEFSTRUCT is loaded: a no-op in ordinary dotcl.
             ;; :compile-toplevel ONLY: the registration must run in the HOST
             ;; while dotcl compiles this target file (that is when genesis, which
             ;; runs later in the same host, reads the classoid table), and it
             ;; must NOT be emitted into the target fasl: genesis cold-loads that
             ;; fasl into the SBCL core, where the dotcl symbol below does not
             ;; exist.  %DEFSTRUCT is already fbound at XC-compile time (Phase 1
             ;; loaded defstruct.lisp before the compile pass).
             ,@(let ((ds (and (find-package "SB-XC")
                              (find-symbol "DEFSTRUCT" "SB-XC"))))
                 (when (and ds (macro-function ds))
                   `((eval-when (:compile-toplevel)
                       (dotcl.cil-compiler::%xc-defstruct-register ',(cdr form))))))
             ;; Register struct type in CLOS class registry (only for non-typed structs).
             ;; eval-when :compile-toplevel ensures struct inheritance is visible during
             ;; compile-file macro expansions (e.g. coalton's (assert (subtypep type 'node))).
             ,@(unless type-option
                 `((eval-when (:compile-toplevel :load-toplevel :execute)
                     (%register-struct-class ',name ',(or include-name nil) ,@(mapcar (lambda (s) `',(car s)) all-slots))
                     (%set-struct-slot-initforms ',name ',(mapcar #'cadr all-slots))
                     ;; Re-register *struct-info* at load time so that (:include name) works
                     ;; even when this file is loaded from FASL without recompilation.
                     ;; Full slot info is preserved (including default forms) so child constructors
                     ;; inherit correct defaults.
                     (dotcl.cil-compiler::%register-struct-info
                       ',name ',(or include-name nil) ',conc-prefix ',base-offset
                       ',(mapcar #'copy-list all-slots)
                       ;; Not in the cross-compiled core: quoting the accessor
                       ;; names there interns them in DOTCL-INTERNAL, which
                       ;; shadows the compiler's functions of the same names.
                       ,@(unless *cross-compiling* `(',accessor-names)))
                     )
                   ;; Load time only: what this expansion recorded about the
                   ;; accessors, for an image that loads the fasl without
                   ;; having expanded the DEFSTRUCT.
                   ,@(let ((form (%struct-accessors-proclamation
                                  name struct-version
                                  (loop for acc in accessor-names
                                        for inherited in inherited-accessor-p
                                        collect (if inherited nil acc))
                                  all-slots)))
                       (when form (list form)))
                   ;; Which slots are stored raw. Emitted only when at least
                   ;; one qualifies, so a structure that never used :TYPE
                   ;; produces exactly the forms it produced before. :INCLUDE
                   ;; needs nothing extra: ALL-SLOTS is already the parent's
                   ;; slots followed by this one's, so the child's layout has
                   ;; the parent's raw slots in the same positions.
                   ;;
                   ;; OUTSIDE the EVAL-WHEN: %STRUCT-REGISTER-LAYOUT is a
                   ;; runtime primitive and does not exist on the cross-compile
                   ;; host, which evaluates what the EVAL-WHEN contains. The
                   ;; layout is only needed where structures are actually built,
                   ;; so load time in the target is the right and only place.
                   ;;
                   ;; A structure with no raw slot still registers once it has
                   ;; been redefined: the instance has to know which definition
                   ;; built it, and that is what the registration carries. A
                   ;; structure at version 0 with nothing raw registers nothing,
                   ;; which is every structure in a program that never redefines
                   ;; one -- they keep the layout-free constructor exactly.
                   ,@(let* ((standard (null type-option))
                            (raw (and standard (%struct-raw-layout all-slots)))
                            (layout (or raw
                                        (and standard (plusp struct-version)
                                             (%struct-full-layout all-slots)))))
                       ;; A binding declared to hold this structure can fetch
                       ;; the raw array once, but only if there is one. Recorded
                       ;; here rather than in the accessor loop because this is
                       ;; the one place that already decides the question, and
                       ;; RAW is already the map a call site needs.
                       (if raw
                           (setf (gethash name *struct-raw-layouts*)
                                 (cons struct-version raw))
                           (remhash name *struct-raw-layouts*))
                       (when layout
                         `((%struct-register-layout ',name ',layout ,struct-version))))))
             ;; Constructors
             ,@(let ((ctor-forms nil))
                 (dolist (spec constructor-specs)
                   (when spec
                     (cond
                       ((eq (car spec) :keyword)
                        ;; Build &key params and local var names, handling constant slot names (T, NIL, etc.)
                        (let* ((slot-vars (mapcar (lambda (s)
                                                    (let ((sname (car s)))
                                                      ;; Use a gensym for the &key var when the slot
                                                      ;; name is constant OR a SPECIAL variable.
                                                      ;; Binding a special slot name (e.g. a slot
                                                      ;; literally named *st-60*) as the &key var
                                                      ;; would create a special binding that shadows
                                                      ;; that variable in LATER slots' default forms,
                                                      ;; so a default referencing *st-60* read the
                                                      ;; slot value instead of the dynamic value
                                                      ;; (ANSI STRUCTURE-60-1).
                                                      (if (or (constantp sname)
                                                              (%runtime-special-p sname))
                                                          (gensym (symbol-name sname))
                                                          sname)))
                                                  all-slots))
                               (key-params (mapcar (lambda (s var)
                                                     (if (eq var (car s))
                                                         (list (car s) (cadr s))
                                                         (list (list (intern (symbol-name (car s)) "KEYWORD") var) (cadr s))))
                                                   all-slots slot-vars)))
                          (cond
                            ((null type-option)
                             ;; Standard struct constructor
                             (push `(defun ,(cadr spec) (&key ,@key-params)
                                      ,(%with-slot-checks
                                        (mapcar (lambda (s v) (%slot-check-stmt v s name))
                                                all-slots slot-vars)
                                        `(%make-struct (quote ,name) ,@slot-vars)))
                                   ctor-forms))
                            ((eq type-option 'list)
                             ;; List-typed constructor: use ctor-layout for correct layout
                             (let ((body-elems (mapcar (lambda (elem)
                                                         (cond ((null elem) nil)
                                                               ((and (consp elem) (eq (car elem) :name))
                                                                `',(cadr elem))
                                                               ((and (consp elem) (eq (car elem) :slot))
                                                                ;; Find the var for this slot
                                                                (let ((pos (position (cadr elem) all-slots :key #'car)))
                                                                  (if pos (nth pos slot-vars) (cadr elem))))
                                                               (t nil)))
                                                       ctor-layout)))
                               (push `(defun ,(cadr spec) (&key ,@key-params)
                                        ,(%with-slot-checks
                                          (mapcar (lambda (s v) (%slot-check-stmt v s name))
                                                  all-slots slot-vars)
                                          `(list ,@body-elems)))
                                     ctor-forms)
                               (push (%typed-ctor-registration (cadr spec) name all-slots ctor-layout :list)
                                     ctor-forms)))
                            (t
                             ;; Vector-typed constructor: use ctor-layout for correct layout
                             (let* ((elem-type (and (consp type-option) (consp (cdr type-option))
                                                    (cadr type-option)))
                                    (padding (if elem-type *struct-padding-form* nil))
                                    (body-elems (mapcar (lambda (elem)
                                                          (cond ((null elem) padding)
                                                                ((and (consp elem) (eq (car elem) :name))
                                                                 `',(cadr elem))
                                                                ((and (consp elem) (eq (car elem) :slot))
                                                                 (let ((pos (position (cadr elem) all-slots :key #'car)))
                                                                   (if pos (nth pos slot-vars) (cadr elem))))
                                                                (t nil)))
                                                        ctor-layout)))
                               (push `(defun ,(cadr spec) (&key ,@key-params)
                                        ,(%with-slot-checks
                                          (mapcar (lambda (s v) (%slot-check-stmt v s name))
                                                  all-slots slot-vars)
                                          (if elem-type
                                              (%typed-vector-struct-form elem-type body-elems)
                                              `(vector ,@body-elems))))
                                     ctor-forms)
                               (unless elem-type
                                 (push (%typed-ctor-registration (cadr spec) name all-slots ctor-layout :vector)
                                       ctor-forms)))))))
                       ((eq (car spec) :boa)
                        (push (generate-boa-constructor (cadr spec) (caddr spec) all-slots name
                                                        type-option named-p initial-offset)
                              ctor-forms)))))
                 (nreverse ctor-forms))
             ;; Call-site construction for the keyword constructors. Emitted AFTER
             ;; the DEFUNs above so that the DEFUN handler's invalidation (which
             ;; drops a stale entry when a name is redefined) does not drop this one.
             ,@(when (null type-option)
                 (let ((regs nil))
                   (dolist (spec constructor-specs)
                     (when (and spec (eq (car spec) :keyword) (cadr spec))
                       (push `(eval-when (:compile-toplevel :load-toplevel :execute)
                                (dotcl.cil-compiler::%register-struct-keyword-ctor
                                 ',(cadr spec) ',name
                                 ',(mapcar (lambda (s)
                                             (intern (symbol-name (car s)) "KEYWORD"))
                                           all-slots)
                                 ',(mapcar #'cadr all-slots)
                                 ',(mapcar #'copy-list all-slots)))
                             regs))
                     ;; A BOA constructor taking only required parameters, each
                     ;; one a distinct slot: the same call-site construction.
                     (when (and spec (eq (car spec) :boa) (cadr spec)
                                (let ((ll (caddr spec)))
                                  (and (listp ll)
                                       (every (lambda (p) (and p (symbolp p)
                                                               (not (member p lambda-list-keywords))
                                                               (assoc p all-slots)))
                                              ll)
                                       (= (length ll) (length (remove-duplicates ll))))))
                       (push `(eval-when (:compile-toplevel :load-toplevel :execute)
                                (dotcl.cil-compiler::%register-struct-boa-ctor
                                 ',(cadr spec) ',name
                                 ',(mapcar (lambda (s)
                                             (intern (symbol-name (car s)) "KEYWORD"))
                                           all-slots)
                                 ',(mapcar #'cadr all-slots)
                                 ',(mapcar #'copy-list all-slots)
                                 ',(mapcar (lambda (p) (intern (symbol-name p) "KEYWORD"))
                                           (caddr spec))))
                             regs)))
                   (nreverse regs)))
             ;; Accessors (for all slots including inherited)
             ,@(loop for s in all-slots
                     for acc in accessor-names
                     for idx in slot-indices
                     for i from 0
                     for inherited in inherited-accessor-p
                     unless inherited
                     collect (cond
                               ((null type-option)
                                `(defun ,acc (obj)
                                   (%struct-ref obj ,(%pack-slot-index i struct-version) ',name)))
                               ((eq type-option 'list)
                                `(defun ,acc (obj) (nth ,idx obj)))
                               (t
                                `(defun ,acc (obj) (aref obj ,idx)))))
             ;; A call to a vector reader is compiled as the AREF it is. After
             ;; the DEFUNs above: a DEFUN of the name drops the entry.
             ,@(when (and type-option (not (eq type-option 'list)) accessor-names)
                 `((eval-when (:compile-toplevel :load-toplevel :execute)
                     (dotcl.cil-compiler::%register-typed-vector-struct-accessors
                      ',accessor-names ',slot-indices))))
             ;; Setf accessor functions (skip :read-only slots)
             ,@(loop for s in all-slots
                     for acc in accessor-names
                     for idx in slot-indices
                     for i from 0
                     for inherited in inherited-accessor-p
                     unless (or inherited (getf (cddr s) :read-only))
                     collect (cond
                               ((null type-option)
                                `(defun (setf ,acc) (value obj)
                                   ,@(remove nil (list (%slot-check-stmt 'value s name)))
                                   (%struct-set obj ,(%pack-slot-index i struct-version) value ',name)
                                   value))
                               ((eq type-option 'list)
                                `(defun (setf ,acc) (value obj)
                                   ,@(remove nil (list (%slot-check-stmt 'value s name)))
                                   (setf (nth ,idx obj) value)))
                               (t
                                `(defun (setf ,acc) (value obj)
                                   ,@(remove nil (list (%slot-check-stmt 'value s name)))
                                   (setf (aref obj ,idx) value)))))
             ;; (setf (acc obj) v) of an untyped writable slot is that AREF store.
             ,@(when (and type-option (not (eq type-option 'list)) accessor-names)
                 (let ((acc-list nil) (idx-list nil))
                   (loop for s in all-slots
                         for acc in accessor-names
                         for idx in slot-indices
                         for inherited in inherited-accessor-p
                         unless (or inherited (getf (cddr s) :read-only) (getf (cddr s) :type))
                           do (push acc acc-list) (push idx idx-list))
                   (when acc-list
                     `((eval-when (:compile-toplevel :load-toplevel :execute)
                         (dotcl.cil-compiler::%register-typed-vector-struct-setters
                          ',(nreverse acc-list) ',(nreverse idx-list)))))))
             ;; Predicate
             ,@(cond
                 ;; Standard struct: always generate predicate if effective-pred-name
                 ((null type-option)
                  (when effective-pred-name
                    `((defun ,effective-pred-name (obj) (%struct-typep obj ',name))
                      (eval-when (:compile-toplevel :load-toplevel :execute)
                        (dotcl.cil-compiler::%register-struct-predicate
                         ',effective-pred-name ',name)))))
                 ;; Typed struct with :named: generate type-specific predicate
                 ((and type-option named-p effective-pred-name)
                  ;; Find the child's own name tag position in ctor-layout
                  (let ((name-pos (if ctor-layout
                                      ;; Search from the end for the child's name tag
                                      (let ((pos nil))
                                        (loop for elem in ctor-layout
                                              for i from 0
                                              when (and (consp elem) (eq (car elem) :name)
                                                        (eq (cadr elem) name))
                                              do (setf pos i))
                                        (or pos (or initial-offset 0)))
                                      (or initial-offset 0))))
                    (if (eq type-option 'list)
                        `((defun ,effective-pred-name (obj)
                            (and (consp obj)
                                 (eq (nth ,name-pos obj) ',name))))
                        `((defun ,effective-pred-name (obj)
                            (and (vectorp obj)
                                 (> (length obj) ,name-pos)
                                 (eq (aref obj ,name-pos) ',name)))))))
                 ;; Typed struct without :named: no predicate
                 (t nil))
             ;; Copier
             ,@(when copy-name
                 (cond
                   ((null type-option)
                    `((defun ,copy-name (obj)
                        (unless (%struct-typep obj ',name)
                          (error 'type-error :datum obj :expected-type ',name))
                        (%copy-struct obj))))
                   ((eq type-option 'list)
                    `((defun ,copy-name (obj) (copy-list obj))))
                   (t
                    `((defun ,copy-name (obj) (copy-seq obj))))))
             ;; Print-function / print-object (CLHS 8.1.3)
             ,@(when (and (null type-option)
                          print-fn-raw (not (eq print-fn-raw :bare)) (cadr print-fn-raw))
                 `((defmethod print-object ((obj ,name) stream)
                     (funcall (function ,(cadr print-fn-raw)) obj stream
                              (%print-object-depth)))))
             ,@(when (and (null type-option)
                          print-obj-raw (not (eq print-obj-raw :bare)) (cadr print-obj-raw))
                 `((defmethod print-object ((obj ,name) stream)
                     (funcall (function ,(cadr print-obj-raw)) obj stream))))
             ;; Documentation (CLHS 8.1)
             ,@(when struct-doc
                 (append
                  (list `(funcall #'(setf documentation) ,struct-doc ',name 'structure))
                  (unless type-option
                    (list `(funcall #'(setf documentation) ,struct-doc ',name 'type)
                          `(funcall #'(setf documentation) ,struct-doc
                                    (find-class ',name) 'type)
                          `(funcall #'(setf documentation) ,struct-doc
                                    (find-class ',name) t)))))
             ,@(unless type-option
                 `((eval-when (:compile-toplevel :load-toplevel :execute)
                     (%register-struct-reader ',name ',standard-keyword-ctor))))
             ;; Return type name
             ',name))))

;;; --- defclass ---
(defun %defclass-check-shape (form)
  "Signal a PROGRAM-ERROR unless FORM is (DEFCLASS name (superclass*) (slot-spec*) class-option*)
   with the pieces in the shapes CLHS gives: a symbol name, a proper list of symbols, slot specs
   that are a symbol or (symbol {option value}*) with an even option list, and class options
   that are lists whose :METACLASS and :DOCUMENTATION take one argument and appear once and
   whose :DEFAULT-INITARGS takes an even list."
  (flet ((bad (control &rest args)
           (error 'program-error :format-control (concatenate 'string "DEFCLASS: " control)
                                 :format-arguments args)))
    (unless (and (consp (cdr form)) (consp (cddr form)) (consp (cdddr form)) (listp (cddddr form))
                 (null (cdr (last form))))
      (bad "malformed form ~S" form))
    (let ((name (cadr form)) (supers (caddr form)) (slots (cadddr form)) (options (cddddr form)))
      (unless (and name (symbolp name)) (bad "the class name must be a symbol: ~S" name))
      (unless (and (listp supers) (null (cdr (last supers))) (every #'symbolp supers))
        (bad "the superclass list must be a proper list of symbols: ~S" supers))
      (unless (and (listp slots) (null (cdr (last slots)))) (bad "the slot list must be a proper list: ~S" slots))
      (dolist (spec slots)
        (cond ((and spec (symbolp spec)))
              ((and (consp spec) (symbolp (car spec)) (car spec)
                    (null (cdr (last spec))) (evenp (length (cdr spec)))))
              (t (bad "malformed slot specification ~S" spec)))
        (when (consp spec)
          (do ((p (cdr spec) (cddr p))) ((null p))
            (when (and (eq (car p) :documentation) (cadr p) (not (stringp (cadr p))))
              (bad "the :documentation of slot ~S must be a string: ~S" (car spec) (cadr p))))))
      (let ((seen nil))
        (dolist (opt options)
          (unless (and (consp opt) (symbolp (car opt))
                       (or (not (member (car opt) '(:metaclass :documentation :default-initargs)))
                           (null (cdr (last opt)))))
            (bad "malformed class option ~S" opt))
          (case (car opt)
            (:metaclass
             (unless (and (consp (cdr opt)) (null (cddr opt)) (symbolp (cadr opt)))
               (bad "malformed :metaclass option ~S" opt)))
            (:documentation
             (unless (and (consp (cdr opt)) (null (cddr opt)) (stringp (cadr opt)))
               (bad "malformed :documentation option ~S" opt)))
            (:default-initargs
             (unless (evenp (length (cdr opt))) (bad "malformed :default-initargs option ~S" opt))))
          (when (member (car opt) '(:metaclass :documentation :default-initargs))
            (when (member (car opt) seen) (bad "the ~S class option appears twice" (car opt)))
            (push (car opt) seen)))))))

(setf (gethash 'defclass *macros*)
      (lambda (form)
        ;; (defclass name (supers...) ((slot-name :initarg :x :initform val :accessor acc) ...)
        ;;   (:default-initargs :key1 val1 :key2 val2 ...))
        (%defclass-check-shape form)
        (let* ((name (cadr form))
               (supers-spec (caddr form))
               (slot-specs (cadddr form))
               (class-options (cddddr form))
               ;; Extract metaclass name for slot-option validation
               (metaclass-name
                 (let ((mc (assoc :metaclass class-options)))
                   (and mc (cadr mc))))
               (custom-metaclass-p
                 (and metaclass-name
                      (not (eq metaclass-name 'standard-class))
                      (not (eq metaclass-name 'cl:standard-class))))
               ;; Validation 1: Check for duplicate slot names
               (_dup-slot-check
                 (let ((slot-names nil))
                   (dolist (spec (or slot-specs '()))
                     (let ((sname (if (symbolp spec) spec (car spec))))
                       (when (member sname slot-names)
                         (error 'program-error
                                :format-control "DEFCLASS ~S: duplicate slot name ~S"
                                :format-arguments (list name sname)))
                       (push sname slot-names)))))
               ;; Validation 2+3: Check for duplicate/unknown slot options
               (_dup-opt-check
                 (dolist (spec (or slot-specs '()))
                   (when (consp spec)
                     (let ((sname (car spec))
                           (props (cdr spec))
                           (seen-initform nil)
                           (seen-type nil)
                           (seen-doc nil)
                           (seen-alloc nil))
                       (loop while props
                             do (let ((key (pop props))
                                      (val (pop props)))
                                  (cond
                                    ((eq key :initform)
                                     (when seen-initform
                                       (error 'program-error
                                              :format-control "DEFCLASS ~S: duplicate :initform option in slot ~S"
                                              :format-arguments (list name sname)))
                                     (setf seen-initform t))
                                    ((eq key :type)
                                     (when seen-type
                                       (error 'program-error
                                              :format-control "DEFCLASS ~S: duplicate :type option in slot ~S"
                                              :format-arguments (list name sname)))
                                     (setf seen-type t))
                                    ((eq key :documentation)
                                     (when seen-doc
                                       (error 'program-error
                                              :format-control "DEFCLASS ~S: duplicate :documentation option in slot ~S"
                                              :format-arguments (list name sname)))
                                     (setf seen-doc t))
                                    ((eq key :allocation)
                                     (when seen-alloc
                                       (error 'program-error
                                              :format-control "DEFCLASS ~S: duplicate :allocation option in slot ~S"
                                              :format-arguments (list name sname)))
                                     ;; CLHS 7.1.2: :instance or :class. Anything
                                     ;; else used to be accepted and then treated
                                     ;; as :instance, silently.
                                     ;; That rule is about STANDARD-CLASS. AMOP has the
                                     ;; metaclass decide what an allocation means, so
                                     ;; under a custom metaclass the keyword is not ours
                                     ;; to reject -- the same rule the unknown-slot-option
                                     ;; check below follows.
                                     (unless (or custom-metaclass-p
                                                 (member val '(:instance :class)))
                                       (error 'program-error
                                              :format-control "DEFCLASS ~S: :allocation must be :INSTANCE or :CLASS in slot ~S, got ~S"
                                              :format-arguments (list name sname val)))
                                     (setf seen-alloc t))
                                    ((eq key :initarg)
                                     ;; CLHS 7.1.2: an initarg name is a symbol.
                                     ;; A non-symbol used to be stored and then
                                     ;; never match anything at MAKE-INSTANCE.
                                     (unless (symbolp val)
                                       (error 'program-error
                                              :format-control "DEFCLASS ~S: :initarg must be a symbol in slot ~S, got ~S"
                                              :format-arguments (list name sname val))))
                                    ((eq key :reader) nil)
                                    ((eq key :writer) nil)
                                    ((eq key :accessor) nil)
                                    (t
                                     (unless custom-metaclass-p
                                       (error 'program-error
                                              :format-control "DEFCLASS ~S: unknown slot option ~S in slot ~S"
                                              :format-arguments (list name key sname)))))))))))
               ;; Validation 4: a class option other than :DEFAULT-INITARGS,
               ;; :DOCUMENTATION and :METACLASS.
               ;;
               ;; AMOP does not leave these to DEFCLASS: each one becomes an initarg
               ;; to the metaclass, named by the option and valued by the option's
               ;; CDR. So (ORIGINAL-NAME . T) passes ORIGINAL-NAME the value T, and
               ;; (MY-OPT A B) passes MY-OPT the value (A B) -- unevaluated, as slot
               ;; option values are. Under STANDARD-CLASS there is no metaclass to
               ;; interpret the option and it stays an error, which is the same rule
               ;; the unknown-slot-option check above follows.
               (extra-class-initargs
                 (let ((extras nil))
                   (dolist (opt class-options (nreverse extras))
                     (when (consp opt)
                       (let ((opt-name (car opt)))
                         (unless (member opt-name '(:default-initargs :documentation :metaclass))
                           (unless custom-metaclass-p
                             (error 'program-error
                                    :format-control "DEFCLASS ~S: unknown class option ~S"
                                    :format-arguments (list name opt-name)))
                           (push (cons opt-name (cdr opt)) extras)))))))
               ;; Validation 5: Check for duplicate :default-initargs keys
               (_dup-initargs-check
                 (dolist (opt class-options)
                   (when (and (consp opt) (eq (car opt) :default-initargs))
                     (let ((pairs (cdr opt))
                           (seen-keys nil))
                       (loop while pairs
                             do (let ((key (pop pairs))
                                      (val (pop pairs)))
                                  (when (member key seen-keys)
                                    (error 'program-error
                                           :format-control "DEFCLASS ~S: duplicate :default-initargs key ~S"
                                           :format-arguments (list name key)))
                                  (push key seen-keys)))))))
               ;; Parse each slot spec
               (parsed-slots
                 (mapcar (lambda (spec)
                           (if (symbolp spec)
                               (list spec nil nil nil nil nil nil nil nil nil) ; (name initargs initform-present initform accessor reader writer allocation custom-opts type)
                               (let* ((sname (car spec))
                                      (props (cdr spec))
                                      (initargs nil)
                                      (initform nil)
                                      (initform-present nil)
                                      (accessors nil)
                                      (readers nil)
                                      (writers nil)
                                      (allocation nil)
                                      (custom-opts nil)
                                      ;; the keys that have already been seen twice, so a
                                      ;; third occurrence appends rather than nesting
                                      (multi-opts nil)
                                      (slot-type nil)
                                      (slot-doc nil))
                                 (loop while props
                                       do (let ((key (pop props))
                                                (val (pop props)))
                                            (cond
                                              ((eq key :initarg) (push val initargs))
                                              ((eq key :initform) (setf initform val) (setf initform-present t))
                                              ((eq key :accessor) (push val accessors))
                                              ((eq key :reader) (push val readers))
                                              ((eq key :writer) (push val writers))
                                              ;; A metaclass-defined allocation also goes
                                              ;; into the raw plist: the two standard ones
                                              ;; are carried by the slot definition itself,
                                              ;; anything else has to reach the metaclass.
                                              ((eq key :allocation)
                                               (setf allocation val)
                                               (unless (member val '(:instance :class))
                                                 (push (cons key val) custom-opts)))
                                              ;; :type is kept for introspection
                                              ;; (slot-definition-type); dotcl does not
                                              ;; check slot values against it. It also
                                              ;; stays in custom-opts below when a custom
                                              ;; metaclass wants to see the raw plist.
                                              ;; AMOP hands the slot documentation to
                                              ;; EFFECTIVE-SLOT-DEFINITION-CLASS and
                                              ;; DOCUMENTATION reads it back off the
                                              ;; slot definition, so it has to reach
                                              ;; the runtime rather than stay in the
                                              ;; raw plist.
                                              ((eq key :documentation)
                                               (setf slot-doc val))
                                              ((eq key :type)
                                               (setf slot-type val)
                                               (push (cons key val) custom-opts))
                                              ;; Non-standard slot options (allowed under a custom
                                              ;; metaclass) are passed to DIRECT-SLOT-DEFINITION-CLASS
                                              ;; and seed the custom slotd's Lisp slots.
                                              ;; AMOP: a slot option given more than
                                              ;; once reaches DIRECT-SLOT-DEFINITION-CLASS
                                              ;; as a list of the values. One occurrence
                                              ;; stays the value itself, which is what
                                              ;; the other hosts do.
                                              (t (let ((seen (assoc key custom-opts)))
                                                   (cond
                                                     ((null seen)
                                                      (push (cons key val) custom-opts))
                                                     ((member key multi-opts)
                                                      (setf (cdr seen)
                                                            (append (cdr seen) (list val))))
                                                     (t
                                                      (setf (cdr seen) (list (cdr seen) val))
                                                      (push key multi-opts))))))))
                                 (list sname initargs initform-present initform accessors readers writers allocation
                                       (nreverse custom-opts) slot-type slot-doc))))
                         (or slot-specs '())))
               ;; register :reader/:accessor names as slot-reader hints
               ;; (side effect at macro-expansion time, mirroring *struct-accessors*).
               (%reader-reg (progn
                              (dolist (ps parsed-slots)
                                (dolist (r (append (fifth ps) (sixth ps))) ; accessors + readers
                                  (setf (gethash r *clos-accessor-readers*) t))
                                ;; accessors + writers -> (setf NAME) call-site hint
                                (dolist (w (append (fifth ps) (seventh ps)))
                                  (setf (gethash w *clos-accessor-writers*) t)))
                              nil))
               ;; Parse class options for :default-initargs
               (default-initargs-forms
                 (let ((result nil))
                   (dolist (opt class-options result)
                     (when (and (consp opt) (eq (car opt) :default-initargs))
                       (let ((pairs (cdr opt)))
                         (loop while pairs
                               do (let ((key (pop pairs))
                                        (val (pop pairs)))
                                    (push (list key val) result))))))))
               ;; Extract :documentation class option (string or nil)
               (class-doc
                 (let ((result nil))
                   (dolist (opt class-options result)
                     (when (and (consp opt) (eq (car opt) :documentation)
                                (stringp (cadr opt)))
                       (setf result (cadr opt))))))
               ;; Build super classes list expression
               (supers-expr (if (null supers-spec)
                                'nil
                                `(list ,@(mapcar (lambda (s) `(%find-or-forward-class ',s)) supers-spec))))
               ;; Build slot-def list expression
               (slotdefs-expr
                 `(list ,@(mapcar (lambda (ps)
                                    (let* ((sname (first ps))
                                           (initargs (second ps))
                                           (initform-present (third ps))
                                           (initform (fourth ps))
                                           (allocation (eighth ps))
                                           (custom-opts (ninth ps))
                                           (base
                                             (if (eq allocation :class)
                                                 `(%make-slot-def-with-allocation
                                                   ',sname
                                                   ,(if initargs
                                                        `(list ,@(mapcar (lambda (ia) `',ia) (reverse initargs)))
                                                        'nil)
                                                   ,(if initform-present
                                                        `(lambda () ,initform)
                                                        'nil)
                                                   'class)
                                                 `(%make-slot-def
                                                   ',sname
                                                   ,(if initargs
                                                        `(list ,@(mapcar (lambda (ia) `',ia) (reverse initargs)))
                                                        'nil)
                                                   ,(if initform-present
                                                        `(lambda () ,initform)
                                                        'nil)))))
                                      ;; Under a custom metaclass, attach the non-standard slot
                                      ;; options so DIRECT-SLOT-DEFINITION-CLASS can dispatch on
                                      ;; them. Values are quoted (CLOS does not evaluate slot
                                      ;; option values).
                                      (let* ((accessors (fifth ps))
                                             (readers (sixth ps))
                                             (writers (seventh ps))
                                             (slot-type (tenth ps))
                                             (slot-doc (nth 10 ps))
                                             ;; AMOP: an :accessor contributes both a
                                             ;; reader NAME and the writer (SETF NAME).
                                             (reader-names (reverse (append readers accessors)))
                                             (writer-names (append (reverse writers)
                                                                   (mapcar (lambda (a) (list 'setf a))
                                                                           (reverse accessors))))
                                             (with-opts
                                               (if (and custom-metaclass-p custom-opts)
                                                   `(%slot-def-raw-options
                                                     ,base
                                                     (list ,@(mapcan (lambda (kv)
                                                                       (list `',(car kv) `',(cdr kv)))
                                                                     custom-opts)))
                                                   base)))
                                        ;; Introspectable attributes DEFCLASS already knows.
                                        ;; Emitted only when there is something to say, so
                                        ;; the common slot keeps its two-call expansion.
                                        (let ((with-attrs
                                                (if (or reader-names writer-names slot-type
                                                initform-present)
                                            `(%slot-def-attrs
                                              ,with-opts
                                              (list ,@(mapcar (lambda (r) `',r) reader-names))
                                              (list ,@(mapcar (lambda (w) `',w) writer-names))
                                              ',slot-type
                                              ;; The initform as source: the thunk
                                              ;; cannot be turned back into it, and
                                              ;; SLOT-DEFINITION-INITFORM must return it.
                                              ',(and initform-present initform))
                                            with-opts)))
                                          ;; The documentation gets its own call, so a
                                          ;; slot without one emits nothing extra and
                                          ;; a FASL built before this keeps finding the
                                          ;; attribute setter it was compiled against.
                                          (if slot-doc
                                              `(%slot-def-doc ,with-attrs ',slot-doc)
                                              with-attrs)))))
                                  parsed-slots)))
               ;; Accessor definitions
               (accessor-defs
                 (let ((defs nil))
                   (dolist (ps parsed-slots (nreverse defs))
                     (let ((sname (first ps))
                           (accessors (fifth ps))
                           (readers (sixth ps))
                           (writers (seventh ps)))
                       ;; The reader, writer and :accessor methods of the slot are defined by one call at
                       ;; load time (%DEFINE-SLOT-ACCESSOR-METHODS): the methods are the ones DEFMETHOD makes
                       ;; for them, without each one being compiled into the file.
                       (when (or accessors readers writers)
                         (push `(%define-slot-accessor-methods ',name ',sname ',accessors ',readers ',writers) defs))
                       (dolist (accessor accessors)
                         ;; Register setf expander: calls (setf accessor) GF so that
                         ;; :around and other qualifier methods are properly dispatched.
                         (let ((acc accessor))
                           (setf (gethash (%setf-key accessor) *setf-expanders*)
                                 (lambda (place value)
                                   (when (/= (length (cdr place)) 1)
                                     (error 'program-error
                                            :format-control
                                            "Wrong number of arguments for accessor SETF"))
                                   (let ((tmp (gensym "V"))
                                         (obj (gensym "O")))
                                     ;; The object form is a subform of the place: it is
                                     ;; evaluated before the new value (CLHS 5.1.1.1).
                                     ;; FUNCALL of #'(SETF acc), not the bare
                                     ;; ((SETF acc) ...) operator form. The operator
                                     ;; of a compound form must be a symbol or a
                                     ;; lambda expression (CLHS 3.1.2.1.2), so the
                                     ;; bare form is not a Lisp expression at all and
                                     ;; code walkers reject it -- iterate refuses to
                                     ;; walk a body containing one. Dispatch through
                                     ;; the generic function is the same either way.
                                     `(let* ((,obj ,(cadr place))
                                             (,tmp ,value))
                                        (funcall #'(setf ,acc) ,tmp ,obj)
                                        ,tmp))))))
                       ;; (:reader names, and :writer names, which take (new-value object): see
                       ;; %DEFINE-SLOT-ACCESSOR-METHODS.)
                       nil))))
               ;; Build default-initargs setup form
               (default-initargs-form
                 (when default-initargs-forms
                   (let ((args nil))
                     (dolist (pair (reverse default-initargs-forms))
                       ;; AMOP's canonicalized default initarg is (name form
                       ;; function): the form has to be carried because a thunk
                       ;; cannot be turned back into it.
                       (setf args (append args
                                          (list `',(first pair)
                                                `',(second pair)
                                                `(lambda () ,(second pair))))))
                     `(%set-class-default-initargs
                       (find-class ',name)
                       (list ,@args))))))
          `(progn
             ;; The compile-time effect (CLHS DEFCLASS): the name is noted so
             ;; FIND-CLASS with a macro's environment answers for it while the
             ;; rest of the file is compiled. The class itself is made at load
             ;; time. Left out of the cross-compile, whose host has no
             ;; %COMPILER-DEFCLASS.
             ,@(unless *cross-compiling*
                 `((eval-when (:compile-toplevel)
                     (%compiler-defclass ',name))))
             (%register-class ,(cond
                                 ;; Under a custom metaclass the default initargs are an
                                 ;; initarg of the class metaobject (AMOP), in canonical
                                 ;; (name form function) shape, so the metaclass's
                                 ;; INITIALIZE-INSTANCE sees them and may rewrite them.
                                 (custom-metaclass-p
                                  `(%make-class-full-options
                                    ',name ,supers-expr ,slotdefs-expr
                                    (%find-or-forward-class ',metaclass-name)
                                    (list :direct-default-initargs
                                          (list ,@(mapcar (lambda (pair)
                                                            `(list ',(first pair) ',(second pair)
                                                                   (lambda () ,(second pair))))
                                                          (reverse default-initargs-forms)))
                                          ,@(mapcan (lambda (kv)
                                                      (list `',(car kv) `',(cdr kv)))
                                                    extra-class-initargs))))
                                 ;; The default initargs belong to the class object when it is registered:
                                 ;; registering first and setting them in a next step left a window in which
                                 ;; a redefined class had none, and an instance made in it lacked its defaults.
                                 (default-initargs-form
                                  `(%with-default-initargs
                                    (%make-class ',name ,supers-expr ,slotdefs-expr)
                                    ,(third default-initargs-form)))
                                 (t `(%make-class ',name ,supers-expr ,slotdefs-expr))))
             ,@(when class-doc
                 (list `(funcall #'(setf documentation) ,class-doc ',name 'type)))
             ,@(let ((form (%clos-accessors-proclamation
                            (loop for ps in parsed-slots
                                  append (append (fifth ps) (sixth ps)))
                            (loop for ps in parsed-slots
                                  append (append (fifth ps) (seventh ps))))))
                 (when form (list form)))
             ,@accessor-defs
             (%prune-stale-accessors (find-class ',name))
             (find-class ',name)))))

;;; --- deftype ---
;; Transform deftype lambda-list: unsupplied &optional/&key params default to '* (CLHS 4.2.3)
(defun deftype-default-star (params)
  "Rewrite &optional/&key params without defaults to use '* as default."
  (let ((result '()) (state :required))
    (dolist (p params (nreverse result))
      (cond
        ((member p '(&optional &key &rest &body &whole &environment &aux &allow-other-keys))
         (setf state (if (member p '(&optional &key)) p :other))
         (push p result))
        ((and (member state '(&optional &key)) (symbolp p))
         ;; Bare symbol in &optional/&key: add default '*
         (push (list p ''*) result))
        ((and (member state '(&optional &key)) (consp p) (null (cdr p)))
         ;; (name) without default: add default '*
         (push (list (car p) ''*) result))
        (t (push p result))))))

(defun %deftype-destructuring-p (params)
  "True when the DEFTYPE lambda list PARAMS needs the macro lambda list treatment: &WHOLE,
   &ENVIRONMENT, or a destructuring pattern (a list where a variable goes)."
  (let ((state :required))
    (dolist (p params nil)
      (cond ((member p '(&whole &environment)) (return t))
            ((member p '(&optional &key &rest &body &aux &allow-other-keys))
             (setf state p))
            ((and (eq state :required) (consp p)) (return t))
            ((and (member state '(&optional &key)) (consp p) (consp (car p))
                  (not (eq state '&key)))
             (return t))))))

(defun %deftype-undot-lambda-list (params)
  "PARAMS with a dotted tail (A . D) written as (A &REST D)."
  (if (and (consp params) (cdr (last params)))
      (let ((head (loop for tail = params then (cdr tail)
                        while (consp tail) collect (car tail)))
            (tail (cdr (last params))))
        (append head (list '&rest tail)))
      params))

(defun %deftype-star-pattern (pattern)
  "A destructuring PATTERN of a DEFTYPE lambda list with the unsupplied &OPTIONAL / &KEY
   parameters of the pattern and of the patterns inside it defaulting to *."
  (if (and (consp pattern) (null (cdr (last pattern))))
      (deftype-default-star
       (mapcar (lambda (x) (if (consp x) (%deftype-star-pattern x) x)) pattern))
      pattern))

(defun %deftype-expander-lambda (name params body)
  "The expander function of (DEFTYPE NAME PARAMS . BODY): called with the arguments of the
   type specifier. A plain lambda list is the lambda list of the function; one with
   &WHOLE (bound to the whole specifier), &ENVIRONMENT (bound to NIL: dotcl keeps no
   compile-time environment for types) or destructuring patterns goes through
   DESTRUCTURING-BIND, as DEFMACRO's lambda list does (CLHS 3.4.4)."
  (setf params (%deftype-undot-lambda-list params))
  (multiple-value-bind (decls forms) (extract-declarations body)
    (if (not (%deftype-destructuring-p params))
        `(lambda ,(deftype-default-star params)
           ,@decls
           (block ,name ,@forms))
        (let ((args (gensym "ARGS")) (whole nil) (env nil) (clean '()) (state :required))
          (loop while params
                do (let ((p (pop params)))
                     (cond ((eq p '&whole) (setf whole (pop params)))
                           ((eq p '&environment) (setf env (pop params)))
                           (t
                            (when (member p '(&optional &key &rest &body &aux)) (setf state p))
                            (push (cond ((and (eq state '&optional) (consp p) (consp (car p)) (null (cdr p)))
                                         (list (car p) nil))
                                        ((and (eq state '&optional) (consp p) (consp (car p)))
                                         p)
                                        ((and (member state '(&optional &key)) (symbolp p)
                                              (not (member p '(&optional &key))))
                                         (list p ''*))
                                        ((and (member state '(&optional &key)) (consp p) (symbolp (car p)) (null (cdr p)))
                                         (list (car p) ''*))
                                        ((and (eq state :required) (consp p))
                                         (%deftype-star-pattern p))
                                        (t p))
                                  clean)))))
          (setf clean (nreverse clean))
          `(lambda (&rest ,args)
             (let (,@(when whole `((,whole (cons ',name ,args))))
                   ,@(when env `((,env nil))))
               (declare (ignorable ,@(remove nil (list whole env))))
               (destructuring-bind ,clean ,args
                 ,@decls
                 (block ,name ,@forms))))))))

(setf (gethash 'deftype *macros*)
      (lambda (form)
        ;; (deftype name lambda-list &body body)
        ;; Register a type expander: when (typep x '(name ...)) is evaluated,
        ;; the expander is called with the CDR of the type specifier as args.
        (let* ((name (cadr form))
               (params (or (caddr form) '()))
               (body (%doc-first (cdddr form)))
               ;; CLHS 3.4.11: a leading string is the docstring only when
               ;; another form follows it; alone it is the body.
               (docstring (and (consp body) (stringp (car body)) (cdr body) (car body)))
               (body (if docstring (cdr body) body)))
          `(progn
             ,@(when (and (not *cross-compiling*) (symbolp name))
                 `((%check-package-lock ',name "DEFTYPE")))
             (%register-type-expander ',name ,(%deftype-expander-lambda name params body))
             ,@(when (and docstring (not *cross-compiling*))
                 `((funcall #'(setf documentation) ,docstring ',name 'type)))
             ',name))))

;;; --- define-condition ---
;;; --- define-condition ---
(defun %define-condition-check-shape (form)
  "Signal a PROGRAM-ERROR unless FORM is (DEFINE-CONDITION name (parent*) (slot-spec*) option*)
   with a symbol name, a proper list of parents, slot specs that are a symbol or
   (symbol {option value}*), and options that are lists: :REPORT and :DOCUMENTATION take
   exactly one argument, :DEFAULT-INITARGS an even list, and none appears twice."
  (flet ((bad (control &rest args)
           (error 'program-error :format-control (concatenate 'string "DEFINE-CONDITION: " control)
                                 :format-arguments args)))
    (unless (and (consp (cdr form)) (consp (cddr form)) (consp (cdddr form))
                 (null (cdr (last form))))
      (bad "malformed form ~S" form))
    (let ((name (cadr form)) (parents (caddr form)) (slots (cadddr form)) (options (cddddr form)))
      (unless (and name (symbolp name)) (bad "the condition name must be a symbol: ~S" name))
      ;; A COMMON-LISP symbol names a standard condition type; redefining it (even as a
      ;; subclass of itself) leaves the class precedence lists of every later condition broken.
      (when (eq (symbol-package name) (find-package "COMMON-LISP"))
        (bad "the condition name ~S is a COMMON-LISP symbol and cannot be redefined" name))
      (unless (and (listp parents) (null (cdr (last parents))) (every #'symbolp parents))
        (bad "the parent list must be a proper list of symbols: ~S" parents))
      (unless (and (listp slots) (null (cdr (last slots)))) (bad "the slot list must be a proper list: ~S" slots))
      (dolist (spec slots)
        (unless (or (and spec (symbolp spec))
                    (and (consp spec) (symbolp (car spec)) (car spec)
                         (null (cdr (last spec))) (evenp (length (cdr spec)))))
          (bad "malformed slot specification ~S" spec)))
      (let ((seen nil))
        (dolist (opt options)
          (unless (and (consp opt) (symbolp (car opt)) (null (cdr (last opt))))
            (bad "malformed option ~S" opt))
          (case (car opt)
            (:report (unless (and (consp (cdr opt)) (null (cddr opt))) (bad "malformed :report option ~S" opt)))
            (:documentation (unless (and (consp (cdr opt)) (null (cddr opt)) (or (null (cadr opt)) (stringp (cadr opt))))
                              (bad "malformed :documentation option ~S" opt)))
            (:default-initargs (unless (evenp (length (cdr opt))) (bad "malformed :default-initargs option ~S" opt))))
          (when (member (car opt) seen) (bad "the ~S option appears twice" (car opt)))
          (push (car opt) seen))))))

(setf (gethash 'define-condition *macros*)
      (lambda (form)
        (%define-condition-check-shape form)
        ;; (define-condition name (parents...) (slots...) &rest options)
        ;; -> expand to defclass + return name
        ;; Extract :report option to generate print-object method
        (let* ((name (cadr form))
               (parents (caddr form))
               (parents (or parents '(condition)))
               (slots (cadddr form))
               (options (cddddr form))
               (defclass-options nil)
               (report-option nil))
          (do ((rest options (cdr rest)))
              ((null rest))
            (let ((opt (car rest)))
              (cond ((and (consp opt) (eq (car opt) :report))
                     (setf report-option (cadr opt)))
                    ;; (:documentation nil) means no documentation; DEFCLASS does not take it.
                    ((and (consp opt) (eq (car opt) :documentation) (null (cadr opt))))
                    ((consp opt)
                     (push opt defclass-options)))))
          (let* ((validation-form `(%check-condition-parents ',name ',parents))
                 (forms (list `(%defclass ,name ,parents ,slots
                                 ,@(nreverse defclass-options)))))
            (when report-option
              (let ((report-body
                      (cond ((stringp report-option)
                             `(write-string ,report-option stream))
                            ((and (consp report-option)
                                  (eq (car report-option) 'lambda))
                             `(funcall ,report-option c stream))
                            (t
                             `(funcall (function ,report-option) c stream)))))
                (push `(defmethod print-object ((c ,name) stream)
                         (if *print-escape*
                             (call-next-method)
                             ,report-body))
                      forms)))
            `(progn ,validation-form ,@(nreverse forms) ',name)))))

;;; --- define-modify-macro ---
(setf (gethash 'define-modify-macro *macros*)
      (lambda (form)
        ;; (define-modify-macro name lambda-list function &optional doc)
        ;; Uses %dmm-helper at macroexpansion time for proper single-evaluation semantics.
        (let* ((name (cadr form))
               (lambda-list (caddr form))
               (fn (cadddr form))
               (place-var (gensym "PLACE"))
               ;; Check for &rest parameter
               (rest-pos (position '&rest lambda-list))
               (rest-param (if rest-pos (nth (1+ rest-pos) lambda-list) nil))
               ;; Extract non-rest parameter names (skip &optional/&rest keywords)
               (opt-params (remove-if (lambda (x) (member x '(&optional &rest)))
                                      (mapcar (lambda (x) (if (consp x) (car x) x))
                                              (if rest-pos
                                                  (subseq lambda-list 0 rest-pos)
                                                  lambda-list)))))
          ;; The optional documentation string is the macro's docstring.
          (let ((doc (and (stringp (fifth form)) (list (fifth form)))))
            (if rest-param
                ;; Has &rest: extra-args = (list* opt1 opt2 ... rest-arg)
                `(defmacro ,name (,place-var ,@lambda-list)
                   ,@doc
                   (%dmm-helper ,place-var ',fn (list* ,@opt-params ,rest-param)))
                ;; No &rest: extra-args = (list opt1 opt2 ...)
                `(defmacro ,name (,place-var ,@lambda-list)
                   ,@doc
                   (%dmm-helper ,place-var ',fn (list ,@opt-params))))))))

;;; --- assert ---
(setf (gethash 'assert *macros*)
      (lambda (form)
        ;; (assert test-form [places] [datum args...])
        (let* ((test (cadr form))
               (rest (cddr form))
               (has-places (and rest (listp (car rest))))
               (places (if has-places (car rest) nil))
               (datum-args (if has-places (cdr rest) rest))
               (tag (gensym "ASSERT-")))
          (declare (ignore places))
          (if datum-args
              `(block nil
                 (tagbody ,tag
                   (when ,test (return nil))
                   (restart-case
                     (error ,@datum-args)
                     (continue ()
                       :report (lambda (s) (format s "Retry the assertion."))))
                   (go ,tag)))
              `(block nil
                 (tagbody ,tag
                   (when ,test (return nil))
                   (restart-case
                     (error "Assertion failed: ~S" ',test)
                     (continue ()
                       :report (lambda (s) (format s "Retry the assertion."))))
                   (go ,tag)))))))

;;; --- make-instance (simple version for 5.5a) ---
(setf (gethash 'make-instance *macros*)
      (lambda (form)
        ;; (make-instance 'class-name :initarg1 val1 :initarg2 val2 ...)
        ;; For quoted class names, optimize to direct call.
        ;; For other expressions (instances, variables), go through GF dispatch.
        (when (null (cdr form))
          (error 'program-error :format-control "MAKE-INSTANCE: requires at least 1 argument"))
        (let ((class-expr (cadr form))
              (initargs (cddr form)))
          (if (and (consp class-expr) (eq (car class-expr) 'quote))
              ;; Quoted class name: use direct path
              `(%make-instance-with-initargs ,class-expr ,@initargs)
              ;; Non-quoted: the generic function when a program method exists,
              ;; else its default method called directly (MAKE-INSTANCE-DYN).
              `(%make-instance-dyn ,class-expr ,@initargs)))))

;;; --- with-accessors ---
;;; The argument shapes of WITH-SLOTS, WITH-ACCESSORS, WITH-HASH-TABLE-ITERATOR,
;;; WITH-PACKAGE-ITERATOR, WITH-OUTPUT-TO-STRING and WITH-INPUT-FROM-STRING.
(defun %with-form-bad (who control &rest args)
  (error 'program-error :format-control "~S: ~?" :format-arguments (list who control args)))

(defun %check-with-slot-form (form)
  "(WITH-SLOTS (slot-entry*) instance-form body*) and (WITH-ACCESSORS ((variable accessor)*)
   instance-form body*), whose entries are SLOT or (VARIABLE SLOT) / (VARIABLE ACCESSOR)."
  (let ((who (car form)))
    (unless (and (consp (cdr form)) (consp (cddr form)) (null (cdr (last form))))
      (%with-form-bad who "malformed form ~S" form))
    (let ((entries (cadr form)))
      (unless (and (listp entries) (null (cdr (last entries))))
        (%with-form-bad who "the entry list must be a proper list: ~S" entries))
      (dolist (e entries)
        (unless (if (eq who 'with-slots)
                    (or (and e (symbolp e))
                        (and (consp e) (consp (cdr e)) (null (cddr e)) (symbolp (car e)) (car e) (symbolp (cadr e))))
                    (and (consp e) (consp (cdr e)) (null (cddr e)) (symbolp (car e)) (car e) (symbolp (cadr e))))
          (%with-form-bad who "malformed entry ~S" e))))))

(defun %check-with-iterator-form (form)
  "(WITH-HASH-TABLE-ITERATOR (name hash-table-form) body*) and
   (WITH-PACKAGE-ITERATOR (name package-list-form symbol-type+) body*)."
  (let ((who (car form)))
    (unless (and (consp (cdr form)) (null (cdr (last form))))
      (%with-form-bad who "malformed form ~S" form))
    (let ((spec (cadr form)))
      (unless (and (consp spec) (null (cdr (last spec))) (car spec) (symbolp (car spec)) (consp (cdr spec)))
        (%with-form-bad who "malformed iterator specification ~S" spec))
      (if (eq who 'with-hash-table-iterator)
          (unless (null (cddr spec)) (%with-form-bad who "malformed iterator specification ~S" spec))
          (progn
            (unless (cddr spec) (%with-form-bad who "at least one symbol type is required: ~S" spec))
            (dolist (type (cddr spec))
              (unless (member type '(:internal :external :inherited))
                (%with-form-bad who "~S is not one of :INTERNAL, :EXTERNAL and :INHERITED" type))))))))

(defun %check-with-string-stream-form (form)
  "(WITH-OUTPUT-TO-STRING (var [string-form [:element-type type]]) body*) and
   (WITH-INPUT-FROM-STRING (var string-form [:index place] [:start n] [:end n]) body*)."
  (let ((who (car form)))
    (unless (and (consp (cdr form)) (null (cdr (last form))))
      (%with-form-bad who "malformed form ~S" form))
    (let ((spec (cadr form)))
      (unless (and (consp spec) (null (cdr (last spec))) (symbolp (car spec)))
        (%with-form-bad who "malformed specification ~S" spec))
      (let* ((out (eq who 'with-output-to-string))
             (tail (cdr spec)))
        (when (and (not out) (null tail)) (%with-form-bad who "the string form is required: ~S" spec))
        ;; WITH-OUTPUT-TO-STRING has always taken the keywords directly after the variable too
        (unless (and out (consp tail) (keywordp (car tail)))
          (when tail (setf tail (cdr tail))))
        (unless (evenp (length tail)) (%with-form-bad who "malformed keyword arguments in ~S" spec))
        (do ((p tail (cddr p))) ((null p))
          (unless (member (car p) (if out '(:element-type) '(:index :start :end)))
            (%with-form-bad who "unknown keyword argument ~S in ~S" (car p) spec)))))))

(setf (gethash 'with-accessors *macros*)
      (lambda (form)
        (%check-with-slot-form form)
        ;; (with-accessors ((variable-name accessor-name) ...) instance-form body...)
        ;; Expands to symbol-macrolet so reads/writes go through accessor calls.
        (let* ((slots (cadr form))
               (obj-form (caddr form))
               (body (cdddr form))
               (obj-var (gensym "OBJ")))
          `(let ((,obj-var ,obj-form))
             (symbol-macrolet ,(mapcar (lambda (s)
                                         (if (consp s)
                                             `(,(car s) (,(cadr s) ,obj-var))
                                             `(,s (,s ,obj-var))))
                                       slots)
               ,@body)))))

;;; --- with-slots ---
(setf (gethash 'with-slots *macros*)
      (lambda (form)
        (%check-with-slot-form form)
        ;; (with-slots (slot-entry...) instance-form body...)
        ;; slot-entry ::= slot-name | (variable-name slot-name)
        ;; Expands to symbol-macrolet so reads/writes go through slot-value.
        (let* ((slots (cadr form))
               (obj-form (caddr form))
               (body (cdddr form))
               (obj-var (gensym "OBJ")))
          `(let ((,obj-var ,obj-form))
             (symbol-macrolet ,(mapcar (lambda (s)
                                         (if (consp s)
                                             `(,(car s) (slot-value ,obj-var ',(cadr s)))
                                             `(,s (slot-value ,obj-var ',s))))
                                       slots)
               ,@body)))))

;;; --- defgeneric ---
;;; The checks DEFGENERIC and DEFMETHOD share: a generic function name, and the lambda list
;;; of a generic function (CLHS 3.4.2: no &aux, no init forms, no supplied-p variables).
(defun %gf-check-name (who name)
  (unless (or (and name (symbolp name))
              (and (consp name) (eq (car name) 'setf) (consp (cdr name))
                   (null (cddr name)) (symbolp (cadr name)) (cadr name)))
    (error 'program-error :format-control "~S: ~S is not a function name"
                          :format-arguments (list who name))))

(defun %gf-check-lambda-list (who ll)
  "Signal a PROGRAM-ERROR unless LL is a generic function lambda list (CLHS 3.4.2)."
  (flet ((bad (control &rest args)
           (error 'program-error :format-control (concatenate 'string "~S: " control)
                                 :format-arguments (cons who args))))
    (unless (and (listp ll) (null (cdr (last ll)))) (bad "the lambda list ~S is not a proper list" ll))
    (let ((state :required) (seen nil) (stage 0))
      (flet ((note (var)
               (unless (and var (symbolp var)) (bad "~S is not a variable name in ~S" var ll))
               (when (member var seen) (bad "the variable ~S appears twice in ~S" var ll))
               (push var seen)))
        (dolist (p ll)
          (cond
            ((member p '(&optional &rest &key &allow-other-keys &aux))
             (when (eq p '&aux) (bad "&AUX is not allowed in ~S" ll))
             (let ((n (ecase p (&optional 1) (&rest 2) (&key 3) (&allow-other-keys 4))))
               (when (or (< n stage) (and (= n stage) (/= n 4)) (and (= n 4) (< stage 3)))
                 (bad "~S is out of place in ~S" p ll))
               (setf stage n state (case p (&optional :optional) (&rest :rest) (&key :key) (t :aok)))))
            ((and (symbolp p) (> (length (symbol-name p)) 0) (char= (char (symbol-name p) 0) #\&))
             (bad "~S is not allowed in ~S" p ll))
            (t
             (ecase state
               (:required (note p))
               (:rest (note p) (setf state :after-rest))
               (:optional (cond ((symbolp p) (note p))
                                ((and (consp p) (null (cdr p))) (note (car p)))
                                (t (bad "malformed optional parameter ~S" p))))
               (:key (cond ((symbolp p) (note p))
                           ((and (consp p) (null (cdr p)))
                            (if (consp (car p))
                                (if (and (consp (cdar p)) (null (cddar p)) (symbolp (caar p)))
                                    (note (cadar p))
                                    (bad "malformed keyword parameter ~S" p))
                                (note (car p))))
                           (t (bad "malformed keyword parameter ~S" p))))
               ((:after-rest :aok) (bad "unexpected ~S in ~S" p ll))))))
        (when (eq state :rest) (bad "&REST needs a variable in ~S" ll))))))

(defun %defgeneric-check-shape (form)
  "Signal a PROGRAM-ERROR unless FORM is (DEFGENERIC name lambda-list option*) with a valid
   generic function lambda list and options that are lists, with the single-use ones (everything
   but :METHOD and DECLARE) appearing once and :DOCUMENTATION / :GENERIC-FUNCTION-CLASS /
   :METHOD-CLASS taking exactly one argument."
  (flet ((bad (control &rest args)
           (error 'program-error :format-control (concatenate 'string "DEFGENERIC: " control)
                                 :format-arguments args)))
    (unless (and (consp (cdr form)) (consp (cddr form)) (null (cdr (last form))))
      (bad "malformed form ~S" form))
    (%gf-check-name 'defgeneric (cadr form))
    (%gf-check-lambda-list 'defgeneric (caddr form))
    (let ((seen nil))
      (dolist (opt (cdddr form))
        (unless (and (consp opt) (symbolp (car opt)) (null (cdr (last opt))))
          (bad "malformed option ~S" opt))
        (let ((n (symbol-name (car opt))))
          (cond
            ((member n '("DOCUMENTATION" "GENERIC-FUNCTION-CLASS" "METHOD-CLASS") :test #'string=)
             (unless (and (consp (cdr opt)) (null (cddr opt))
                          (if (string= n "DOCUMENTATION") (or (null (cadr opt)) (stringp (cadr opt))) (symbolp (cadr opt))))
               (bad "malformed ~A option ~S" n opt))))
          (cond
            ((string= n "METHOD")
             (unless (member-if #'listp (cdr opt)) (bad "malformed :METHOD option ~S" opt)))
            ((string= n "DECLARE"))
            (t (when (member n seen :test #'string=) (bad "the ~A option appears twice" n))
               (push n seen))))))))

(setf (gethash 'defgeneric *macros*)
      (lambda (form)
        (%defgeneric-check-shape form)
        (%note-mv-tail-function (cadr form))
        (when (symbolp (cadr form)) (setf (gethash (cadr form) *gf-call-names*) t))
        ;; (defgeneric name (params...) &optional options...)
        ;; options: (:documentation "..."), (:method-combination ...), (:method qual (params...) body...)
        (let* ((name (cadr form))
               (params (caddr form))
               (options (cdddr form))
               (plain-params (loop for p in params
                                   until (member p '(&optional &rest &key &aux &body &allow-other-keys))
                                   collect p))
               (arity (length plain-params))
               ;; Parse lambda list structure for congruence checking (CLHS 7.6.4)
               (gf-required-count 0)
               (gf-optional-count 0)
               (gf-has-rest nil)
               (gf-has-key nil)
               (gf-has-allow-other-keys nil)
               (gf-keyword-names nil)
               ;; :argument-precedence-order as a permutation of required-param
               ;; indices. nil = natural order. Computed below after validation.
               (apo-order nil)
               ;; Extract :method-combination option: (:method-combination name [arg1 arg2 ...])
               (mc-opt (find-if (lambda (opt)
                                  (and (consp opt)
                                       (symbolp (car opt))
                                       (string= (symbol-name (car opt)) "METHOD-COMBINATION")))
                                options))
               (mc-name (if mc-opt (cadr mc-opt) nil))
               (mc-order (if mc-opt (caddr mc-opt) nil))
               ;; For long-form: extra args after name
               (mc-args (if (and mc-opt (cddr mc-opt)) (cddr mc-opt) nil))
               ;; The standard method combination takes no arguments (CLHS DEFGENERIC).
               (mc-standard-check
                 (when (and mc-opt (symbolp mc-name) mc-name
                            (string= (symbol-name mc-name) "STANDARD")
                            (cddr mc-opt))
                   (error 'program-error
                          :format-control "DEFGENERIC ~S: the STANDARD method combination takes no arguments, but ~S was given"
                          :format-arguments (list name (cddr mc-opt)))))
               ;; Extract :method options for inline method definitions
               (method-opts (remove-if-not (lambda (opt)
                                             (and (consp opt)
                                                  (symbolp (car opt))
                                                  (string= (symbol-name (car opt)) "METHOD")))
                                           options))
               ;; Extract :generic-function-class option
               (gf-class-opt (find-if (lambda (opt)
                                        (and (consp opt)
                                             (symbolp (car opt))
                                             (string= (symbol-name (car opt)) "GENERIC-FUNCTION-CLASS")))
                                      options))
               (gf-class-name (if gf-class-opt (cadr gf-class-opt) nil))
               ;; The :method-class option: the class DEFMETHOD makes this function's methods.
               (method-class-opt (find-if (lambda (opt)
                                            (and (consp opt)
                                                 (symbolp (car opt))
                                                 (string= (symbol-name (car opt)) "METHOD-CLASS")))
                                          options))
               ;; Known option keywords
               (known-opts '("DOCUMENTATION" "METHOD-COMBINATION" "METHOD"
                             "ARGUMENT-PRECEDENCE-ORDER" "DECLARE" "GENERIC-FUNCTION-CLASS"
                             "METHOD-CLASS")))
          ;; Parse lambda list structure for congruence checking
          (let ((ll-state :required))
            (dolist (p params)
              (cond
                ((eq p '&optional) (setf ll-state :optional))
                ((eq p '&rest) (setf ll-state :rest))
                ((eq p '&key) (setf gf-has-key t) (setf ll-state :key))
                ((eq p '&allow-other-keys) (setf gf-has-allow-other-keys t))
                (t (case ll-state
                     (:required (setf gf-required-count (1+ gf-required-count)))
                     (:optional (setf gf-optional-count (1+ gf-optional-count)))
                     (:rest (setf gf-has-rest t))
                     (:key (push (if (consp p)
                                     (if (consp (car p)) (caar p) (car p))
                                     p)
                                 gf-keyword-names)))))))  ; collect &key param names
          ;; Validate options at macro-expansion time
          ;; Check for unknown options
          (dolist (opt options)
            (when (and (consp opt) (symbolp (car opt)))
              (let ((oname (symbol-name (car opt))))
                (unless (member oname known-opts :test #'string=)
                  (error 'program-error :format-control "DEFGENERIC ~S: unknown option ~S"
                         :format-arguments (list name (car opt)))))))
          ;; Check for duplicate :documentation
          (let ((doc-count 0))
            (dolist (opt options)
              (when (and (consp opt) (symbolp (car opt))
                         (string= (symbol-name (car opt)) "DOCUMENTATION"))
                (setf doc-count (1+ doc-count))))
            (when (> doc-count 1)
              (error 'program-error :format-control "DEFGENERIC ~S: duplicate :documentation"
                     :format-arguments (list name))))
          ;; Check :argument-precedence-order for duplicates and completeness
          (let ((apo (find-if (lambda (opt)
                                (and (consp opt) (symbolp (car opt))
                                     (string= (symbol-name (car opt)) "ARGUMENT-PRECEDENCE-ORDER")))
                              options)))
            (when apo
              (let ((apo-params (cdr apo)))
                ;; Check for duplicates
                (let ((seen nil))
                  (dolist (p apo-params)
                    (when (member p seen)
                      (error 'program-error :format-control "DEFGENERIC ~S: duplicate in :argument-precedence-order: ~S"
                             :format-arguments (list name p)))
                    (push p seen)))
                ;; Check that all listed params are required params
                (dolist (p apo-params)
                  (unless (member p plain-params)
                    (error 'program-error :format-control "DEFGENERIC ~S: :argument-precedence-order names ~S which is not a required parameter"
                           :format-arguments (list name p))))
                ;; CLHS 7.1.4: :argument-precedence-order must be a permutation of ALL required params
                (dolist (p plain-params)
                  (unless (member p apo-params)
                    (error 'program-error :format-control "DEFGENERIC ~S: :argument-precedence-order is missing required parameter ~S"
                           :format-arguments (list name p))))
                ;; Permutation of required-param positions in precedence order
                (setf apo-order (mapcar (lambda (p) (position p plain-params)) apo-params)))))
          ;; Check lambda list congruency for inline :method forms (CLHS 7.6.4)
          (dolist (mopt method-opts)
            ;; Qualifiers are the non-NIL symbols before the specialized lambda
            ;; list; there may be any number of them (CLHS DEFMETHOD).
            (let ((mparams (find-if #'listp (cdr mopt)))
                  (m-req 0) (m-opt 0) (m-rest nil) (m-key nil)
                  (m-allow-other-keys nil) (m-keyword-names nil))
              (let ((state :required))
                (dolist (p mparams)
                  (cond
                    ((member p '(&optional)) (setf state :optional))
                    ((member p '(&rest &body)) (setf state :rest))
                    ((eq p '&key) (setf m-key t) (setf state :key))
                    ((eq p '&aux) (setf state :aux))
                    ((eq p '&allow-other-keys) (setf m-allow-other-keys t))
                    (t (case state
                         (:required (setf m-req (1+ m-req)))
                         (:optional (setf m-opt (1+ m-opt)))
                         (:rest (setf m-rest t))
                         (:key (push (if (consp p)
                                         (if (consp (car p)) (caar p) (car p))
                                         p)
                                     m-keyword-names))
                         (otherwise nil))))))
              ;; Rule 1: same number of required
              (when (/= gf-required-count m-req)
                (error 'program-error :format-control "DEFGENERIC ~S: inline method has ~D required parameter(s) but generic function has ~D"
                       :format-arguments (list name m-req gf-required-count)))
              ;; Rule 2: same number of optional
              (when (and (/= gf-optional-count m-opt) (not (or m-rest m-key)))
                (error 'program-error :format-control "DEFGENERIC ~S: inline method has ~D optional parameter(s) but generic function has ~D"
                       :format-arguments (list name m-opt gf-optional-count)))
              ;; Rule 3 (bidirectional): if any mentions &rest/&key, all must
              (when (and (or gf-has-rest gf-has-key) (not (or m-rest m-key)))
                (error 'program-error :format-control "DEFGENERIC ~S: inline method must accept &rest or &key because the generic function does"
                       :format-arguments (list name)))
              (when (and (or m-rest m-key) (not (or gf-has-rest gf-has-key)))
                (error 'program-error :format-control "DEFGENERIC ~S: generic function must accept &rest or &key because the inline method does"
                       :format-arguments (list name)))
              ;; Rule 4: if GF has &key with names, method must accept all of them.
              ;; Not applied when the GF has &allow-other-keys (as in SBCL).
              (when (and gf-has-key gf-keyword-names (not m-allow-other-keys)
                         (not gf-has-allow-other-keys)
                         (not (and m-rest (not m-key))))
                (dolist (kw gf-keyword-names)
                  (unless (member (symbol-name kw) (mapcar #'symbol-name m-keyword-names) :test #'string=)
                    (error 'program-error :format-control "DEFGENERIC ~S: inline method does not accept keyword ~S required by the generic function"
                           :format-arguments (list name kw)))))))
          `(progn
             ;; CLHS: signal program-error if name is a special operator or macro
             ,@(when (symbolp name)
                 `((when (special-operator-p ',name)
                     (error 'program-error :format-control "DEFGENERIC: ~S names a special operator"
                            :format-arguments (list ',name)))
                   (when (macro-function ',name)
                     (error 'program-error :format-control "DEFGENERIC: ~S names a macro"
                            :format-arguments (list ',name)))))
             ;; A name in a locked package is refused before anything is touched: the
             ;; ordinary-function check below makes the name unbound first, and the lock
             ;; would then fire in FMAKUNBOUND with the standard function already gone. A name
             ;; that is a generic function already (PRINT-OBJECT, INITIALIZE-INSTANCE) is
             ;; left alone by that check and is let through, as SBCL does.
             ,@(when (symbolp name)
                 `((unless (and (fboundp ',name) (typep (fdefinition ',name) 'generic-function))
                     (%check-package-lock ',name "DEFGENERIC"))))
             ;; CLHS 7.6.1 recommends signaling program-error, but SBCL-compatible
             ;; behavior is to warn and replace (many real libraries rely on this).
             (when (and (fboundp ',name)
                        (not (typep (fdefinition ',name) 'generic-function)))
               (warn "DEFGENERIC: ~S is being redefined as a generic function, but it was previously defined as an ordinary function."
                     ',name)
               (fmakunbound ',name))
             (let ((%gf (flet ((%default-gf ()
                                 ,(if gf-class-name
                                      ;; :generic-function-class specified: always create a new instance of
                                      ;; that class, even if a GF already exists with a different class.
                                      ;; AMOP: the name reaches the instance as the :NAME initarg.
                                      ;; A generic function that already has that class stays: its
                                      ;; DEFMETHOD methods are not removed by a DEFGENERIC (CLHS DEFGENERIC).
                                      `(let ((%old-gf (%find-gf ',name)))
                                         (if (and %old-gf (eq (class-of %old-gf) (find-class ',gf-class-name)))
                                             %old-gf
                                             (let ((%new-gf (make-instance ',gf-class-name :name ',name
                                                                           :lambda-list ',params)))
                                               (%register-gf ',name %new-gf)
                                               %new-gf)))
                                      ;; No :generic-function-class: reuse existing GF or create
                                      ;; standard one, unless another thread registers one first.
                                      `(or (%find-gf ',name)
                                           (%register-gf-if-absent ',name (%make-gf ',name ,arity))))))
                          ;; AMOP: DEFGENERIC goes through ENSURE-GENERIC-FUNCTION-USING-CLASS
                          ;; once the program has a method on it that applies.
                          (let ((%existing (%find-gf ',name)))
                            (if (%egf-overridden-p %existing)
                                (%egf-via-protocol ',name %existing
                                                   (list :lambda-list ',params
                                                         ,@(when gf-class-name
                                                             `(:generic-function-class (find-class ',gf-class-name))))
                                                   #'%default-gf)
                                (%default-gf))))))
               ;; CLHS: "methods defined by previous defgeneric forms are removed"
               (%clear-defgeneric-inline-methods %gf)
               (%register-gf ',name %gf)
               (%set-gf-lambda-list-info %gf ,gf-required-count ,gf-optional-count
                                         ,(if gf-has-rest t nil)
                                         ,(if gf-has-key t nil)
                                         ,(if gf-has-allow-other-keys t nil)
                                         (list ,@(mapcar (lambda (k) `',k) gf-keyword-names))
                                         (list ,@apo-order)
                                         ',params)
               ;; A DEFGENERIC that redefines a generic function replaces its method
               ;; combination (CLHS 7.7: the new definition is what stays), so the
               ;; absence of the option puts the standard combination back.
               (%set-method-combination %gf ',(or mc-name 'standard))
               (%set-method-combination-order
                %gf ',(if (and mc-order (symbolp mc-order) (string= (symbol-name mc-order) "MOST-SPECIFIC-LAST"))
                          mc-order
                          'most-specific-first))
               (%set-method-combination-args %gf (list ,@mc-args))
               ;; AMOP: defgeneric asks for the method combination metaobject by
               ;; name. dotcl decides the combination from the symbol either way;
               ;; the call is what a generic function class specializes.
               (%note-method-combination %gf ',(or mc-name 'standard) (list ,@mc-args))
               ;; (declare ...) option: AMOP reads the same list back with
               ;; GENERIC-FUNCTION-DECLARATIONS, which is what closer-mop asks for.
               ;; CLHS allows the option once; appending keeps a repeated one from
               ;; silently dropping the earlier specifiers.
               ,@(let ((decls nil))
                   (dolist (opt options)
                     (when (and (consp opt) (symbolp (car opt))
                                (string= (symbol-name (car opt)) "DECLARE"))
                       (setf decls (append decls (cdr opt)))))
                   (if decls `((%set-gf-declarations %gf (quote ,decls))) nil))
               ,@(when (and method-class-opt (cadr method-class-opt))
                   `((%set-gf-method-class %gf (find-class ',(cadr method-class-opt)))))
               ;; Set symbol-function to the GF object directly
               (setf (fdefinition ',name) %gf))
             ;; The :documentation option. Stored after the GF is installed so
             ;; that the GF object carries it as well as the name. Skipped in
             ;; the cross compile, where (SETF DOCUMENTATION) does not exist yet.
             ,@(let ((doc-opt (find-if (lambda (opt)
                                         (and (consp opt) (symbolp (car opt))
                                              (string= (symbol-name (car opt)) "DOCUMENTATION")))
                                       options)))
                 (when (and doc-opt (stringp (cadr doc-opt)) (not *cross-compiling*))
                   `((funcall #'(setf documentation) ,(cadr doc-opt) ',name 'function))))
             ;; Process inline :method definitions and mark them as from defgeneric
             ,@(mapcar (lambda (mopt)
                         `(let ((%m (defmethod ,name ,@(cdr mopt))))
                            (%mark-defgeneric-inline-method (%find-gf ',name) %m)
                            %m))
                       method-opts)
             ,@(let ((form (%gf-call-names-proclamation name))) (when form (list form)))
             (fdefinition ',name)))))

;;; ---------------------------------------------------------------------------
;;; call-next-method / next-method-p capture helpers for defmethod
;;;
;;; Problem: dotcl compiled (call-next-method) emits (:call "Runtime.CallNextMethod")
;;; which reads _nextMethodChain / _nextMethodIndex from thread-statics at CALL TIME.
;;; When a method body passes a continuation (e.g. via with-sheet-medium) to an inner
;;; generic function, that inner dispatch overwrites the thread-statics with its own
;;; chain.  Any compiled (call-next-method) inside the continuation then sees the
;;; wrong chain -> "no next method" error.
;;;
;;; Fix: at method entry, capture the current cnm/nmp symbol-functions (which are
;;; closures created by InvokeWithNextMethods that capture the correct chain in locals)
;;; into ordinary Lisp local variables.  Replace all (call-next-method ...) /
;;; (next-method-p) / #'call-next-method / #'next-method-p in the body with funcall
;;; of these locals.  Nested lambdas in the body close over these locals, so the
;;; correct chain is available regardless of any nested GF dispatch.
;;;
;;; %has-cnm-p -- predicate: does FORM (recursively) use call-next-method or next-method-p?
;;; %walk-replace-cnm -- replace CNM/NMP forms with (funcall CNM-VAR ...) etc.
;;; ---------------------------------------------------------------------------

(defun %has-cnm-p (form)
  (cond ((atom form) nil)
        ((or (eq (car form) 'call-next-method)
             (eq (car form) 'next-method-p)) t)
        ((and (eq (car form) 'function)
              (consp (cdr form))
              (member (cadr form) '(call-next-method next-method-p) :test #'eq)) t)
        ;; Don't descend into nested defmethod: it has its own CNM context
        ((eq (car form) 'defmethod) nil)
        ;; Use do-loop instead of `some` to handle improper lists safely
        (t (do ((x form (cdr x)))
               ((not (consp x)) nil)
             (when (%has-cnm-p (car x)) (return t))))))

;;; Whether a method body might reach the next-method state of its invocation,
;;; answered conservatively: any mention of CALL-NEXT-METHOD or NEXT-METHOD-P, in
;;; any position (quoted, as data, as a function name), any local macro or
;;; symbol macro definition, and any symbol macro all count as "might". A global
;;; macro call is expanded and its expansion scanned, as the return-from scan of
;;; a DEFUN does (only code positions of the binding forms, an expander error
;;; counts as "might"). A body that answers no is called by dispatch without the
;;; next-method state published.
(defun %next-method-mention-p (form)
  (cond ((consp form)
         (do ((x form (cdr x)))
             ((not (consp x)) (and x (%next-method-mention-p x)))
           (when (%next-method-mention-p (car x)) (return t))))
        ((symbolp form)
         (or (member form '(call-next-method next-method-p macrolet symbol-macrolet)
                     :test #'eq)
             (and form (%symbol-macro-name-p form) t)))
        (t nil)))

(defun %next-method-scan-forms (forms depth)
  (%scan-code-forms (lambda (f) (%next-method-scan f depth)) forms))

(defvar *next-method-scan-local-macros* nil
  "The names of the MACROLET macros whose body %NEXT-METHOD-SCAN is walking.")

(defun %next-method-scan (form depth)
  (cond
    ((atom form) (%next-method-mention-p form))
    ((not (symbolp (car form))) (%next-method-mention-p form))
    ;; (MACROLET defs body...) whose definitions never name call-next-method or
    ;; next-method-p (nor open another macro scope): the calls of its macros expand
    ;; to their own arguments and literal symbols, so the body is walked with those
    ;; calls read as plain forms.
    ((and (eq (car form) 'macrolet) (consp (cdr form)) (listp (cadr form))
          (null (cdr (last (cadr form))))
          (every (lambda (d) (and (consp d) (symbolp (car d)))) (cadr form))
          (not (%next-method-mention-p (cadr form))))
     (let ((*next-method-scan-local-macros*
             (append (mapcar #'car (cadr form)) *next-method-scan-local-macros*)))
       (%next-method-scan-forms (cddr form) depth)))
    ((member (car form) *next-method-scan-local-macros* :test #'eq)
     (do ((x (cdr form) (cdr x)))
         ((not (consp x)) (and x (%next-method-mention-p x)))
       (when (%next-method-scan (car x) depth) (return t))))
    ((member (car form) '(quote macrolet symbol-macrolet compiler-let) :test #'eq)
     (%next-method-mention-p form))
    ((member (car form) '(lambda named-lambda) :test #'eq)
     (let ((namedp (eq (car form) 'named-lambda)))
       (or (%next-method-scan-forms
            (%lambda-list-init-forms (if namedp (caddr form) (cadr form))) depth)
           (%next-method-scan-forms (if namedp (cdddr form) (cddr form)) depth))))
    ((member (car form) '(flet labels) :test #'eq)
     (or (%scan-code-forms
          (lambda (fdef)
            (or (not (consp fdef))
                (%next-method-mention-p (car fdef))
                (%next-method-scan-forms (%lambda-list-init-forms (cadr fdef)) depth)
                (%next-method-scan-forms (cddr fdef) depth)))
          (cadr form))
         (%next-method-scan-forms (cddr form) depth)))
    ((member (car form) '(let let*) :test #'eq)
     (or (%scan-code-forms
          (lambda (b) (and (consp b) (cdr b) (%next-method-scan (cadr b) depth)))
          (cadr form))
         (%next-method-scan-forms (cddr form) depth)))
    ((or (macro-function (car form)) (%macro-expander-here (car form))
         (nth-value 1 (gethash (car form) *macros*)))
     (let ((expander (or (%macro-expander-here (car form))
                         (let ((mf (macro-function (car form))))
                           (and mf (lambda (f) (funcall mf f nil)))))))
       (or (null expander)
           (>= depth *macro-expand-depth-limit*)
           (if (%macro-expander-takes-environment-p (car form) expander)
               t
               (handler-case
                   (let ((expanded (%return-from-scan-macroexpand form expander)))
                     (if (equal expanded form)
                         (%next-method-scan-forms (cdr form) depth)
                         (%next-method-scan expanded (1+ depth))))
                 (error () t))))))
    (t
     (or (%next-method-mention-p (car form))
         (do ((x (cdr form) (cdr x)))
             ((not (consp x)) (and x (%next-method-mention-p x)))
           (when (%next-method-scan (car x) depth) (return t)))))))

(defun %method-body-may-use-next-methods-p (lambda-list body)
  (or (%next-method-scan-forms (%lambda-list-init-forms lambda-list) 0)
      (%next-method-scan-forms body 0)))

;;; Whether DEFMETHOD, expanding now, may tell dispatch that the method body
;;; ignores its next-method state. Only outside any MACROLET or SYMBOL-MACROLET,
;;; whose local definitions the body walk cannot see: the compiler lists the
;;; enclosing local macros in *MACROLET-SHADOWED*, the interpreter hands them to
;;; the expansion in *INTERP-EXPANSION-MACROS*, and both keep symbol macros in
;;; *SYMBOL-MACROS*.
(defun %method-body-ignores-next-methods-p (lambda-list body)
  (and (null *macrolet-shadowed*)
       (null *interp-expansion-macros*)
       (null *symbol-macros*)
       (not (%method-body-may-use-next-methods-p lambda-list body))))

(defun %apply-cnm-form-p (form targets)
  "True when FORM is (APPLY #'CALL-NEXT-METHOD . TARGETS): the arguments the method was called with."
  (and (consp form) (eq (car form) 'apply)
       (consp (cdr form))
       (let ((f (cadr form)))
         (and (consp f) (eq (car f) 'function) (consp (cdr f)) (null (cddr f))
              (eq (cadr f) 'call-next-method)))
       (equal (cddr form) targets)))

(defun %mentions-any-p (form targets)
  (cond ((symbolp form) (and form (member form targets :test #'eq) t))
        ((atom form) nil)
        (t (loop for y = form then (cdr y)
                 while (consp y)
                 thereis (%mentions-any-p (car y) targets)
                 finally (return (and y (%mentions-any-p y targets)))))))

(defun %non-cl-macro-call-p (form)
  "True when FORM, outside quoted data, calls a macro that is not a COMMON-LISP one. Such a macro
   may name a variable of the method (setq it, or read it) without the symbol showing in the body."
  (cond ((atom form) nil)
        ((member (car form) '(quote function)) nil)
        ((and (symbolp (car form))
              (not (eq (symbol-package (car form)) (find-package "COMMON-LISP")))
              (or (%macro-expander-here (car form)) (macro-function (car form))))
         t)
        (t (loop for y = form then (cdr y)
                 while (consp y)
                 thereis (%non-cl-macro-call-p (car y))))))

(defun %only-in-apply-cnm-p (form targets)
  "True when no symbol of TARGETS occurs in FORM outside the arguments of an
   (APPLY #'CALL-NEXT-METHOD . TARGETS) form. Quoted data counts as an occurrence."
  (cond ((null form) t)
        ((symbolp form) (not (member form targets :test #'eq)))
        ((atom form) t)
        ((eq (car form) 'quote) (not (%mentions-any-p form targets)))
        ((%apply-cnm-form-p form targets) t)
        (t (loop for y = form then (cdr y)
                 while (consp y)
                 always (%only-in-apply-cnm-p (car y) targets)
                 finally (return (or (null y) (%only-in-apply-cnm-p y targets)))))))

(defun %rewrite-apply-cnm (forms lambda-list)
  "FORMS with each (APPLY #'CALL-NEXT-METHOD REQ... REST) -- the required parameters in order and the
   &REST variable of the method, which therefore passes on the arguments it was called with -- made
   (CALL-NEXT-METHOD), which means the same (CLHS 7.6.6.1) and needs neither a closure nor the
   argument list. Done only when the parameters occur nowhere else in the body, so none of them can
   have been changed (macros are not looked into: any other occurrence, a read too, keeps the form)."
  (if (or *macrolet-shadowed* *symbol-macros*
          (member '&optional lambda-list) (member '&aux lambda-list))
      forms
      (let* ((req (loop for p in lambda-list until (member p lambda-list-keywords) collect p))
             (rest-tail (or (member '&rest lambda-list) (member '&body lambda-list)))
             (rest (and rest-tail (cdr rest-tail) (symbolp (cadr rest-tail)) (cadr rest-tail)))
             (targets (and rest (every #'symbolp req) (append req (list rest)))))
        (if (and targets (some (lambda (f) (%contains-apply-cnm-p f targets)) forms)
                 (every (lambda (f) (%only-in-apply-cnm-p f targets)) forms)
                 (notany #'%non-cl-macro-call-p forms))
            (mapcar (lambda (f) (%replace-apply-cnm f targets)) forms)
            forms))))

(defun %contains-apply-cnm-p (form targets)
  (cond ((atom form) nil)
        ((%apply-cnm-form-p form targets) t)
        (t (loop for y = form then (cdr y)
                 while (consp y)
                 thereis (%contains-apply-cnm-p (car y) targets)))))

(defun %replace-apply-cnm (form targets)
  (cond ((atom form) form)
        ((eq (car form) 'quote) form)
        ((%apply-cnm-form-p form targets) '(call-next-method))
        (t (cons (%replace-apply-cnm (car form) targets)
                 (if (consp (cdr form)) (%replace-apply-cnm (cdr form) targets) (cdr form))))))

(defun %walk-replace-cnm (form cv nv)
  "Replace CNM/NMP occurrences in FORM with funcall of CV/NV (local variables)."
  (cond ((atom form) form)
        ;; #'call-next-method -> cv
        ((and (eq (car form) 'function) (consp (cdr form)) (null (cddr form))
              (eq (cadr form) 'call-next-method))
         cv)
        ;; #'next-method-p -> nv
        ((and (eq (car form) 'function) (consp (cdr form)) (null (cddr form))
              (eq (cadr form) 'next-method-p))
         nv)
        ;; (call-next-method ...) -> (funcall cv ...)
        ((eq (car form) 'call-next-method)
         `(funcall ,cv ,@(mapcar (lambda (x) (%walk-replace-cnm x cv nv)) (cdr form))))
        ;; (next-method-p) with no args -> (funcall nv)
        ;; With args: leave as-is so runtime arity check signals program-error
        ((and (eq (car form) 'next-method-p) (null (cdr form)))
         `(funcall ,nv))
        ;; Don't descend into nested defmethod
        ((eq (car form) 'defmethod) form)
        ;; Quoted data is data: (quote (#'call-next-method)) stays as written
        ((eq (car form) 'quote) form)
        ;; The name and lambda list of a local function are not calls (a local function called
        ;; CALL-NEXT-METHOD is undefined by CLHS 11.1.2.1.2; it was a compile error here); its body
        ;; and the body of the form are walked as usual.
        ((and (member (car form) '(flet labels macrolet) :test #'eq)
              (consp (cdr form)) (listp (cadr form)))
         (list* (car form)
                (mapcar (lambda (b)
                          (if (and (consp b) (consp (cdr b)))
                              (list* (car b) (cadr b)
                                     (mapcar (lambda (x) (%walk-replace-cnm x cv nv)) (cddr b)))
                              b))
                        (cadr form))
                (mapcar (lambda (x) (%walk-replace-cnm x cv nv)) (cddr form))))
        ;; Variables named CALL-NEXT-METHOD (the function and variable namespaces are separate): the
        ;; names a binding form introduces are not calls, its init forms and body are walked.
        ((and (member (car form) '(let let* prog prog*) :test #'eq)
              (consp (cdr form)) (listp (cadr form)))
         (list* (car form)
                (mapcar (lambda (b)
                          (if (and (consp b) (consp (cdr b)))
                              (cons (car b) (mapcar (lambda (x) (%walk-replace-cnm x cv nv)) (cdr b)))
                              b))
                        (cadr form))
                (mapcar (lambda (x) (%walk-replace-cnm x cv nv)) (cddr form))))
        ((and (member (car form) '(do do*) :test #'eq)
              (consp (cdr form)) (listp (cadr form)) (consp (cddr form)))
         (list* (car form)
                (mapcar (lambda (b)
                          (if (and (consp b) (consp (cdr b)))
                              (cons (car b) (mapcar (lambda (x) (%walk-replace-cnm x cv nv)) (cdr b)))
                              b))
                        (cadr form))
                (mapcar (lambda (x) (%walk-replace-cnm x cv nv)) (cddr form))))
        ((and (member (car form) '(multiple-value-bind destructuring-bind) :test #'eq)
              (consp (cdr form)))
         (list* (car form) (cadr form)
                (mapcar (lambda (x) (%walk-replace-cnm x cv nv)) (cddr form))))
        ((and (eq (car form) 'lambda) (consp (cdr form)))
         (list* 'lambda (cadr form)
                (mapcar (lambda (x) (%walk-replace-cnm x cv nv)) (cddr form))))
        ;; General recursion over the elements: a list's tail is not itself a form, so
        ;; (LIST CALL-NEXT-METHOD) is the variable, not a call. An improper tail is kept.
        (t (cons (%walk-replace-cnm (car form) cv nv)
                 (%walk-replace-cnm-tail (cdr form) cv nv)))))

(defun %walk-replace-cnm-tail (tail cv nv)
  (if (consp tail)
      (cons (%walk-replace-cnm (car tail) cv nv)
            (%walk-replace-cnm-tail (cdr tail) cv nv))
      tail))

(defun %lambda-form-of (x)
  "The (LAMBDA ...) form of X, which is that form or (FUNCTION (LAMBDA ...)); else NIL."
  (cond ((and (consp x) (eq (car x) 'lambda) (consp (cdr x))) x)
        ((and (consp x) (eq (car x) 'function) (consp (cdr x)) (null (cddr x))
              (consp (cadr x)) (eq (car (cadr x)) 'lambda) (consp (cdr (cadr x))))
         (cadr x))
        (t nil)))

(defun %immediate-lambda-of (form)
  "The lambda FORM calls on the spot: ((LAMBDA ...) args), or the function argument of
   (MULTIPLE-VALUE-CALL / FUNCALL / APPLY fn args), or NIL."
  (cond ((and (consp form) (consp (car form)) (eq (car (car form)) 'lambda)
              (consp (cdr (car form))))
         (car form))
        ((and (consp form) (member (car form) '(multiple-value-call funcall apply) :test #'eq)
              (consp (cdr form)))
         (%lambda-form-of (cadr form)))
        (t nil)))

(defun %immediate-lambda-call-p (form)
  (and (consp form) (listp (cdr form)) (null (cdr (last form)))
       (%immediate-lambda-of form) t))

(defun %immediate-lambda-other-forms (form)
  "The forms of FORM other than the lambda that is called on the spot."
  (if (and (consp (car form)) (eq (car (car form)) 'lambda))
      (cdr form)
      (cddr form)))

;;; %cnm-needs-capture-p -- does the body need the CAPTURED closures, or is a
;;; plain call enough?
;;;
;;; The capture above exists for ONE shape: a use of CALL-NEXT-METHOD that can run
;;; outside this method's dynamic extent -- inside a lambda the body hands to
;;; someone else, or the function object itself. Everywhere else, a direct
;;; (call-next-method) reads the thread state at call time and that state is
;;; correct: a nested generic-function dispatch saves and restores it around
;;; itself, so by the time control is back in this body the chain is this body's
;;; again.
;;;
;;; The distinction is worth making because the capture is not free: it builds
;;; TWO closures (CALL-NEXT-METHOD and NEXT-METHOD-P) on every dispatch, whether
;;; the body uses one, the other, or -- as most methods do -- just calls
;;; (call-next-method) once, directly.
(defun %cnm-needs-capture-p (form)
  (cond ((atom form) nil)
        ;; #'call-next-method / #'next-method-p: the function object itself escapes
        ((and (eq (car form) 'function) (consp (cdr form))
              (member (cadr form) '(call-next-method next-method-p) :test #'eq))
         t)
        ;; A lambda that is called on the spot, by MULTIPLE-VALUE-CALL / FUNCALL /
        ;; APPLY or in the operator position, runs inside this body's dynamic
        ;; extent like the code around it: it does not need the capture. What its
        ;; own body nests inside it still does.
        ((%immediate-lambda-call-p form)
         (let ((fn (%immediate-lambda-of form)))
           (or (some #'%cnm-needs-capture-p (cddr fn))
               (some #'%cnm-needs-capture-p (%immediate-lambda-other-forms form)))))
        ;; A nested function: whatever is inside it may run later, under someone
        ;; else's dispatch.
        ((and (member (car form) '(lambda function flet labels macrolet) :test #'eq)
              (%has-cnm-p form))
         t)
        ;; A nested defmethod has its own context
        ((eq (car form) 'defmethod) nil)
        ;; Quoted data is not code
        ((eq (car form) 'quote) nil)
        (t (do ((x form (cdr x)))
               ((not (consp x)) nil)
             (when (%cnm-needs-capture-p (car x)) (return t))))))

;;; AMOP has DEFMETHOD hand its method lambda to MAKE-METHOD-LAMBDA and compile
;;; what comes back, which is how a generic function class wraps method bodies.
;;; That happens here, at macroexpansion time, because that is when there is a
;;; form to process and a compiler to give it to.
;;;
;;; Two things have to be true. The compiler has to be running inside dotcl --
;;; while cross-compiling the host has no generic functions to ask. And the
;;; generic function has to exist already, since it is its class that decides:
;;; a DEFMETHOD that creates the generic function on the spot gets the
;;; unprocessed lambda, which is the fallback every implementation makes here.
;;; %MAKE-METHOD-LAMBDA-FOR answers with the form unchanged in both cases, and
;;; also while nobody has specialised the protocol.
;;; AMOP's method function takes the arguments as a list and the next methods as
;;; a list, and MAKE-METHOD-LAMBDA answers in that shape -- it is what portable
;;; wrapping code calls the result of CALL-NEXT-METHOD with. Dispatch calls method
;;; functions with the arguments spread, so the answer is converted back here, at
;;; the one place that still has the method's lambda list.
;;;
;;; Only the required parameters can be named. Everything after the first lambda
;;; list keyword is collected by &REST, so optionals, keywords and their defaults
;;; keep being processed by the original lambda, which is inside the answer.
(defun %required-params (lambda-list)
  (let ((r nil))
    (dolist (p lambda-list (nreverse r))
      (when (and (symbolp p)
                 (member p '(&optional &rest &body &key &allow-other-keys &aux)))
        (return (nreverse r)))
      (push p r))))

(defun %respread-method-lambda (lambda-list amop-lambda)
  (let ((required (%required-params lambda-list))
        (more (gensym "MARGS-")))
    `(lambda (,@required &rest ,more)
       (funcall ,amop-lambda
                (list* ,@required ,more)
                (%current-next-methods)))))

(defun %method-lambda-via-protocol (name lambda-form)
  (if *cross-compiling*
      lambda-form
      (let ((processed (%make-method-lambda-for name lambda-form)))
        (cond
          ;; Nobody specialised the protocol, or there was no generic function to
          ;; ask: the form came straight back, and nothing needs converting.
          ((eq processed lambda-form) lambda-form)
          ((and (consp processed) (eq (car processed) 'lambda))
           (%respread-method-lambda (cadr lambda-form) processed))
          (t lambda-form)))))

;;; --- defmethod ---
;;; DEFMETHOD: the name, then qualifiers (non-NIL atoms), then a specialized lambda list.
(defun %defmethod-check-shape (form)
  "Signal a PROGRAM-ERROR unless FORM has a function name and a specialized lambda list: required
   parameters that are a variable or (variable specializer), (EQL form) taking exactly one form,
   and the ordinary &optional / &rest / &key / &aux parameter syntax with distinct variables."
  (flet ((bad (control &rest args)
           (error 'program-error :format-control (concatenate 'string "DEFMETHOD: " control)
                                 :format-arguments args)))
    (unless (and (consp (cdr form)) (null (cdr (last form)))) (bad "malformed form ~S" form))
    (%gf-check-name 'defmethod (cadr form))
    (let ((rest (cddr form)))
      (loop while (and (consp rest) (car rest) (atom (car rest))) do (pop rest))
      (unless (and (consp rest) (listp (car rest)) (null (cdr (last (car rest)))))
        (bad "no specialized lambda list in ~S" form))
      (let ((seen nil) (state :required) (stage 0))
        (labels ((note (var)
                   (unless (and var (symbolp var)) (bad "~S is not a variable name in ~S" var (car rest)))
                   (when (and (member var seen) (not (eq state :aux)))
                     (bad "the variable ~S appears twice in ~S" var (car rest)))
                   (push var seen))
                 (init-spec (p keyp)
                   ;; VAR | (VAR [INIT [SVAR]]); for &key also ((KEYWORD VAR) [INIT [SVAR]])
                   (cond ((symbolp p) (note p))
                         ((and (consp p) (null (cdr (last p))) (<= (length p) 3))
                          (let ((v (car p)))
                            (cond ((and keyp (consp v))
                                   (unless (and (consp (cdr v)) (null (cddr v)) (symbolp (car v)))
                                     (bad "malformed keyword parameter ~S" p))
                                   (note (cadr v)))
                                  (t (note v)))
                            (when (cddr p) (note (caddr p)))))
                         (t (bad "malformed parameter ~S" p)))))
          (dolist (p (car rest))
            (cond
              ((member p '(&optional &rest &body &key &allow-other-keys &aux))
               (let ((n (ecase p (&optional 1) ((&rest &body) 2) (&key 3) (&allow-other-keys 4) (&aux 5))))
                 (when (or (< n stage) (and (= n stage) (/= n 4)) (and (= n 4) (< stage 3)))
                   (bad "~S is out of place in ~S" p (car rest)))
                 (setf stage n state (case p (&optional :optional) ((&rest &body) :rest) (&key :key)
                                       (&aux :aux) (t :aok)))))
              ((and (symbolp p) p (char= (char (symbol-name p) 0) #\&))
               (bad "~S is not allowed in ~S" p (car rest)))
              (t
               (ecase state
                 (:required
                  (cond ((symbolp p) (note p))
                        ((and (consp p) (consp (cdr p)) (null (cddr p)))
                         (note (car p))
                         (let ((spec (cadr p)))
                           (when (and (consp spec) (eq (car spec) 'eql)
                                      (not (and (consp (cdr spec)) (null (cddr spec)))))
                             (bad "malformed EQL specializer ~S" spec))))
                        (t (bad "malformed required parameter ~S" p))))
                 (:optional (init-spec p nil))
                 (:rest (note p) (setf state :after-rest))
                 (:key (init-spec p t))
                 ;; &AUX variables may rebind a parameter, as LET* would
                 (:aux (init-spec p nil))
                 ((:after-rest :aok) (bad "unexpected ~S in ~S" p (car rest)))))))
          (when (eq state :rest) (bad "&REST needs a variable in ~S" (car rest))))))))

(setf (gethash 'defmethod *macros*)
      (lambda (form)
        (%defmethod-check-shape form)
        (%note-mv-tail-function (cadr form))
        (when (symbolp (cadr form)) (setf (gethash (cadr form) *gf-call-names*) t))
        ;; (defmethod name qualifier* ((param1 class1) param2 ...) body...)
        ;; Qualifiers are the non-NIL atoms before the specialized lambda
        ;; list: none, one (:before, :after, :around, progn, ...) or several
        ;; (a user method combination may define patterns such as (:a :b)).
        ;; T and numbers are qualifiers too (CLHS DEFMETHOD).
        (let* ((name (cadr form))
               (rest (cddr form))
               (qualifiers nil)
               (specialized-params nil)
               (body nil))
          (loop while (and (consp rest) (car rest) (atom (car rest)))
                do (push (pop rest) qualifiers))
          (setf qualifiers (nreverse qualifiers))
          (setf specialized-params (car rest))
          (setf body (%doc-first (cdr rest)))
          ;; Extract docstring: first body form is a string with more forms following
          (let* ((docstring (and (consp body) (stringp (car body)) (cdr body) (car body)))
                 (body (if docstring (cdr body) body)))
          ;; Parse specialized parameters: ((p1 class1) p2 ...)
          ;; Build: specializers list, plain parameter names
          ;; Only required params can be specialized; stop at &key/&optional/&rest/etc.
          (let* ((specializers nil)
                 ;; The same specializers as names, while every one is a class
                 ;; name symbol (or absent); :COMPLEX once one is not.
                 (spec-names nil)
                 (plain-params nil)
                 (in-required t))
            (dolist (sp specialized-params)
              (if (and (symbolp sp)
                       (member sp '(&key &optional &rest &body &allow-other-keys &aux)))
                  (progn
                    (setf in-required nil)
                    (push sp plain-params))
                  (if in-required
                      (if (consp sp)
                          (let ((param-name (car sp))
                                (spec (cadr sp)))
                            (push param-name plain-params)
                            ;; Handle EQL specializers: (param (eql value))
                            (cond
                              ((and (consp spec) (eq (car spec) 'eql))
                               (setf spec-names :complex)
                               (push `(%intern-eql-specializer ,(cadr spec)) specializers))
                              ;; A specializer may be a class object, not just a
                              ;; class-name symbol: e.g. (param #.(find-class 'foo)).
                              ;; Use it directly; passing a class object to find-class
                              ;; would fail. SBCL/CCL accept this and real libraries
                              ;; (serapeum) rely on it.
                              ((typep spec 'class)
                               (setf spec-names :complex)
                               (push spec specializers))
                              ;; A .NET type designator: a type-name string, or a form
                              ;; that evaluates to a System.Type / class: e.g.
                              ;; ((x "System.Text.StringBuilder")) or
                              ;; ((x (dotnet:make-generic-type "...List" '("System.Int32")))).
                              ;; %specializer-class registers the CLOS class on the spot,
                              ;; so no instance of the type need exist first, and a
                              ;; FullName disambiguates same-simple-name types.
                              ((or (stringp spec) (consp spec))
                               (setf spec-names :complex)
                               (push `(%specializer-class ,spec) specializers))
                              (t
                               ;; Symbol: the known class wins; a symbol naming only a
                               ;; .NET type resolves to that type's class instead of
                               ;; failing (FIND-CLASS's error is still what surfaces
                               ;; when it is neither).
                               (unless (eq spec-names :complex) (push spec spec-names))
                               (push `(%specializer-class ',spec) specializers))))
                          (progn
                            (push sp plain-params)
                            (unless (eq spec-names :complex) (push t spec-names))
                            (push '(find-class 't) specializers)))
                      (push sp plain-params))))
            (setf specializers (nreverse specializers))
            (unless (eq spec-names :complex) (setf spec-names (nreverse spec-names)))
            (setf plain-params (nreverse plain-params))
            ;; CLHS 7.6.5: The effective method accepts the union of all applicable
            ;; methods' keyword parameters. Individual methods must not reject keywords
            ;; that other applicable methods accept. Add &allow-other-keys to method
            ;; lambdas so per-method CheckNoUnknownKeys doesn't fire incorrectly.
            (when (and (member '&key plain-params)
                       (not (member '&allow-other-keys plain-params)))
              (let ((pos (position '&aux plain-params)))
                (if pos
                    (setf plain-params (append (subseq plain-params 0 pos)
                                               '(&allow-other-keys)
                                               (subseq plain-params pos)))
                    (setf plain-params (append plain-params '(&allow-other-keys))))))
            ;; Parse method lambda list structure for congruence checking (CLHS 7.6.4)
            (let ((m-required-count (length specializers))
                  (m-optional-count 0)
                  (m-has-rest nil)
                  (m-has-key nil)
                  (m-has-allow-other-keys nil)
                  (m-keyword-names nil))
              (let ((ll-state :required))
                (dolist (sp specialized-params)
                  (cond
                    ((eq sp '&optional) (setf ll-state :optional))
                    ((eq sp '&rest) (setf ll-state :rest))
                    ((eq sp '&body) (setf ll-state :rest))
                    ((eq sp '&key) (setf m-has-key t) (setf ll-state :key))
                    ((eq sp '&allow-other-keys) (setf m-has-allow-other-keys t))
                    ((eq sp '&aux) (setf ll-state :aux))
                    (t (case ll-state
                         (:optional (setf m-optional-count (1+ m-optional-count)))
                         (:rest (setf m-has-rest t))
                         (:key (push (if (consp sp)
                                         (if (consp (car sp)) (caar sp) (car sp))
                                         sp)
                                     m-keyword-names))
                         (otherwise nil))))))
              ;; Ensure GF exists (auto-create if not)
              (let* ((qual-list (if qualifiers `(list ,@(mapcar (lambda (q) `',q) qualifiers)) 'nil))
                     (n-params (length plain-params))
                     (raw-method-lambda
                        (let* ((bn (if (and (consp name) (eq (car name) (quote setf)))
                                       (cadr name)
                                       name))
                               (cv (gensym "CNM-"))
                               (nv (gensym "NMP-")))
                          (multiple-value-bind (decls forms) (%split-leading-declares body)
                            (let ((req (loop for p in plain-params
                                             until (member p lambda-list-keywords)
                                             collect p)))
                              (when req
                                (push `(declare (ignorable ,@req)) decls)))
                            (let ((rewritten (%rewrite-apply-cnm forms plain-params)))
                              (unless (eq rewritten forms)
                                (let ((rest-tail (or (member '&rest plain-params) (member '&body plain-params))))
                                  (push `(declare (ignorable ,(cadr rest-tail))) decls)))
                              (setq forms rewritten))
                            (if (some #'%cnm-needs-capture-p forms)
                                `(lambda ,plain-params
                                   ,@decls
                                   ;; Capture THIS invocation's cnm/nmp closures from
                                   ;; thread-local storage (not the global symbol-function,
                                   ;; which a concurrent dispatch would clobber).
                                   (let ((,cv (%captured-call-next-method))
                                         (,nv (%captured-next-method-p)))
                                     (block ,bn
                                       ,@(mapcar (lambda (b)
                                                   (%walk-replace-cnm b cv nv))
                                                 forms))))
                                `(lambda ,plain-params
                                   ,@decls
                                   (block ,bn ,@forms))))))
                     (method-lambda (%method-lambda-via-protocol name raw-method-lambda))
                     ;; The body cannot reach its next-method state, and the lambda
                     ;; is DEFMETHOD's own: dispatch may call it without publishing
                     ;; that state.
                     (ignores-next-methods
                       (and (eq method-lambda raw-method-lambda)
                            (%method-body-ignores-next-methods-p
                             specialized-params body)))
                     ;; The unspecialized lambda list, for METHOD-LAMBDA-LIST
                     ;; (AMOP): the list as written with each specializer dropped.
                     (unspec-ll (let ((req t))
                                  (mapcar (lambda (sp)
                                            (when (member sp lambda-list-keywords)
                                              (setf req nil))
                                            (if (and req (consp sp)) (car sp) sp))
                                          specialized-params))))
               (unless *cross-compiling*
                 (setf method-lambda
                       `(%xref-scope
                         '(defmethod ,name ,@qualifiers
                           ,(loop for sp in specialized-params
                                  until (member sp lambda-list-keywords)
                                  collect (if (consp sp) (cadr sp) t)))
                         ,method-lambda)))
               (if (and (not *cross-compiling*) (listp spec-names))
                ;; Every specializer is a class name: the method is data plus
                ;; one call (%DEFMETHOD-RUN). Spelled out, the steps below cost
                ;; about 150 instructions of top level code per DEFMETHOD, most of
                ;; the top level code of a CLOS-heavy fasl, JITted at every load.
                `(%defmethod-run ',name ',qualifiers ',spec-names ,method-lambda
                                 ',(list n-params m-required-count m-optional-count
                                         (if m-has-rest t nil) (if m-has-key t nil)
                                         (if m-has-allow-other-keys t nil)
                                         m-keyword-names unspec-ll
                                         (if ignores-next-methods t nil))
                                 ,(and (not *cross-compiling*) docstring))
                `(progn
                   ,@(let ((form (%gf-call-names-proclamation name))) (when form (list form)))
                   ;; Auto-create GF if it doesn't exist. %register-gf-if-absent
                   ;; installs both the GF registry entry and sym.Function (so this
                   ;; also handles extending CL generic functions when CL is
                   ;; locked), unless another thread registered one first.
                   ;; The specializers are resolved first: one that fails (an
                   ;; undefined class) must not leave an empty generic function.
                   (let ((%specs (list ,@specializers)))
                   (if (null (%find-gf ',name))
                       (let ((%gf (%make-gf ',name ,n-params)))
                         ;; Auto-created GF takes &key/&rest from the method but NOT
                         ;; specific keyword names: per CLHS, the GF accepts whatever
                         ;; each applicable method accepts (union), so pinning specific
                         ;; keywords from the first method would reject later methods
                         ;; that have different (valid) keyword sets.
                         (%set-gf-lambda-list-info %gf ,m-required-count ,m-optional-count
                                                   ,(if m-has-rest t nil)
                                                   ,(if m-has-key t nil)
                                                   ,(if m-has-allow-other-keys t nil)
                                                   nil nil ',(%implicit-gf-lambda-list unspec-ll))
                         (%register-gf-if-absent ',name %gf)))
                   ;; defmethod returns the method object (CL spec)
                   (let ((%m (%make-method
                               %specs
                               ,qual-list
                               ,method-lambda)))
                     (%set-method-lambda-list-info %m ,m-required-count ,m-optional-count
                                                   ,(if m-has-rest t nil)
                                                   ,(if m-has-key t nil)
                                                   ,(if m-has-allow-other-keys t nil)
                                                   (list ,@(mapcar (lambda (k) `',k) m-keyword-names))
                                                   ;; The unspecialized lambda list, for
                                                   ;; METHOD-LAMBDA-LIST (AMOP): the list as
                                                   ;; written with each specializer dropped.
                                                   ',unspec-ll
                                                   ,(if ignores-next-methods t nil))
                     ;; AMOP: defmethod asks the generic function what class its
                     ;; methods are, and the method is an instance of the answer.
                     (%note-method-class (%find-gf ',name) %m)
                     (%add-method (%find-gf ',name) %m)
                     ,@(when (and docstring (not *cross-compiling*))
                         `((funcall #'(setf documentation) ,docstring %m t)))
                     %m)))))))))))

(defun %implicit-gf-lambda-list (method-ll)
  "The lambda list of the generic function a DEFMETHOD makes when there is none, from METHOD-LL,
   the method's lambda list with the specializers dropped: the parameter names as written, the
   optional ones without their defaults, &REST and &KEY (the keyword names themselves are left
   to each method), without &AUX."
  (let ((out '()) (state :required))
    (dolist (p method-ll (nreverse out))
      (cond ((eq p '&optional) (setf state :optional) (push p out))
            ((member p '(&rest &body)) (setf state :rest) (push '&rest out))
            ((eq p '&key) (setf state :key) (push p out))
            ((eq p '&allow-other-keys) (push p out))
            ((eq p '&aux) (return (nreverse out)))
            ((eq state :required) (push (if (consp p) (car p) p) out))
            ((eq state :optional) (push (if (consp p) (car p) p) out))
            ((eq state :rest) (push p out))))))

;;; What a DEFMETHOD whose specializers are all class names expands to.
;;; INFO is (n-params required optional rest-p key-p allow-other-keys-p
;;; keyword-names unspecialized-lambda-list [ignores-next-methods]); the last is
;;; absent from a FASL compiled before it existed. The steps and their order are the
;;; ones the spelled-out expansion takes.
(defun %defmethod-run (name qualifiers spec-names fn info docstring)
  (destructuring-bind (n-params req opt rest-p key-p aok-p keyword-names ll
                       &optional ignores-next-methods)
      info
    (%load-gf-call-names (list name))
    ;; Auto-create the GF if it does not exist and no other thread registers
    ;; one first. Registering installs both the GF registry entry and the
    ;; function (so this also extends CL generic functions while CL is
    ;; locked). It takes &key/&rest from the method but
    ;; not the keyword names: the GF accepts whatever each applicable method
    ;; accepts.
    ;; The specializers are resolved first: one that fails (an undefined class)
    ;; must not leave an empty generic function behind.
    (let ((classes (mapcar #'%specializer-class spec-names)))
    (when (null (%find-gf name))
      (let ((gf (%make-gf name n-params)))
        (%set-gf-lambda-list-info gf req opt rest-p key-p aok-p nil nil (%implicit-gf-lambda-list ll))
        (%register-gf-if-absent name gf)))
    (let ((m (%make-method classes
                           (copy-list qualifiers)
                           fn)))
      (%set-method-lambda-list-info m req opt rest-p key-p aok-p
                                    (copy-list keyword-names) ll ignores-next-methods)
      ;; AMOP: defmethod asks the generic function what class its methods
      ;; are, and the method is an instance of the answer.
      (%note-method-class (%find-gf name) m)
      (%add-method (%find-gf name) m)
      (when docstring
        (funcall #'(setf documentation) docstring m t))
      m))))

(defun %define-slot-accessor-methods (class-name slot-name accessors readers writers)
  "The reader, writer and :ACCESSOR methods a DEFCLASS slot asks for, defined as the
   expansion used to define them one DEFMETHOD at a time: an :ACCESSOR is a reader and a
   (SETF name) writer, each set aside from and put back over a method of the same name
   on the class (%CLASS-HOOK-SAVE / %CLASS-HOOK-RESTORE) and registered as the slot's
   accessor method; a :READER is the reader alone and a :WRITER takes (new-value object)."
  (flet ((reader-method (name)
           (%defmethod-run name nil (list class-name)
                           (lambda (obj) (declare (ignorable obj)) (slot-value obj slot-name))
                           '(1 1 0 nil nil nil nil (obj) t) nil))
         (register (name)
           ;; The generic function the methods were just added to (what #'NAME names), found the way
           ;; %DEFMETHOD-RUN finds it.
           (%register-accessor-method (%find-gf name) (find-class class-name) slot-name)))
    (dolist (accessor accessors)
      (%class-hook-save accessor class-name nil)
      (reader-method accessor)
      (register accessor)
      (%class-hook-restore accessor class-name nil)
      (%class-hook-save accessor class-name t)
      (let ((setf-name (list 'setf accessor)))
        (%defmethod-run setf-name nil (list t class-name)
                        (lambda (val obj) (declare (ignorable val obj)) (%set-slot-value obj slot-name val) val)
                        '(2 2 0 nil nil nil nil (val obj) t) nil)
        (register setf-name))
      (%class-hook-restore accessor class-name t))
    (dolist (reader readers)
      (%class-hook-save reader class-name nil)
      (reader-method reader)
      (register reader)
      (%class-hook-restore reader class-name nil))
    (dolist (writer writers)
      (%defmethod-run writer nil (list t class-name)
                      (lambda (val obj) (declare (ignorable val obj)) (%set-slot-value obj slot-name val))
                      '(2 2 0 nil nil nil nil (val obj) t) nil)
      (register writer))
    nil))

;;; --- defpackage ---

;; CLHS glossary: a string designator is a string, a symbol, or a character.
;; defpackage's :import-from/:shadowing-import-from accept any of these for the
;; package name and the symbol names.
(defun string-designator-p (x)
  (or (stringp x) (symbolp x) (characterp x)))

(setf (gethash 'defpackage *macros*)
      (lambda (form)
        ;; (defpackage name &rest options)
        (let ((pkg-name (string (cadr form)))
              (options (cddr form))
              (pkg-var (gensym "PKG")))
          ;; === Validation (CLHS 11.2.13) ===
          ;; 0. An option that is not one of the standard ones (or SBCL's :lock and
          ;; :implement, which libraries write) is a PROGRAM-ERROR, so a misspelt
          ;; option is not silently dropped.
          (dolist (option options)
            (unless (and (consp option) (symbolp (car option))
                         (member (car option) '(:nicknames :documentation :use :shadow
                                                :shadowing-import-from :import-from
                                                :export :intern :size :local-nicknames
                                                :lock :implement)))
              (error 'program-error
                     :format-control "DEFPACKAGE ~A: unknown option ~S"
                     :format-arguments (list pkg-name option))))
          ;; 1. Check duplicate :size and :documentation options
          (let ((size-count 0) (doc-count 0))
            (dolist (option options)
              (when (consp option)
                (let ((key (car option)))
                  (when (eq key :size) (incf size-count))
                  (when (eq key :documentation) (incf doc-count)))))
            (when (> size-count 1)
              (error 'program-error
                     :format-control "DEFPACKAGE ~A: duplicate :SIZE option"
                     :format-arguments (list pkg-name)))
            (when (> doc-count 1)
              (error 'program-error
                     :format-control "DEFPACKAGE ~A: duplicate :DOCUMENTATION option"
                     :format-arguments (list pkg-name))))
          ;; 2. Collect name sets and check pairwise disjointness
          (let ((shadow-names nil)
                (shadowing-import-names nil)
                (import-names nil)
                (intern-names nil)
                (export-names nil)
                (nickname-strings nil)
                (local-nicknames nil))   ; list of (nick-str . actual-pkg-str) pairs
            (dolist (option options)
              (when (consp option)
                (let ((key (car option))
                      (args (cdr option)))
                  (cond
                    ((eq key :shadow)
                     (dolist (s args) (push (string s) shadow-names)))
                    ((eq key :shadowing-import-from)
                     (dolist (s (cdr args)) (push (string s) shadowing-import-names)))
                    ((eq key :import-from)
                     (dolist (s (cdr args)) (push (string s) import-names)))
                    ((eq key :intern)
                     (dolist (s args) (push (string s) intern-names)))
                    ((eq key :export)
                     (dolist (s args) (push (string s) export-names)))
                    ((eq key :nicknames)
                     (dolist (n args)
                       (unless (string= (string n) pkg-name)
                         (push (string n) nickname-strings))))
                    ((eq key :local-nicknames)
                     (dolist (pair args)
                       (push (cons (string (car pair)) (string (cadr pair)))
                             local-nicknames)))))))
            ;; Check pairwise disjointness of shadow/shadowing-import/import/intern
            (let ((pairs (list
                          (list shadow-names shadowing-import-names
                                ":SHADOW" ":SHADOWING-IMPORT-FROM")
                          (list shadow-names import-names
                                ":SHADOW" ":IMPORT-FROM")
                          (list shadow-names intern-names
                                ":SHADOW" ":INTERN")
                          (list shadowing-import-names import-names
                                ":SHADOWING-IMPORT-FROM" ":IMPORT-FROM")
                          (list shadowing-import-names intern-names
                                ":SHADOWING-IMPORT-FROM" ":INTERN")
                          (list import-names intern-names
                                ":IMPORT-FROM" ":INTERN"))))
              (dolist (pair pairs)
                (let ((set-a (car pair))
                      (set-b (cadr pair))
                      (name-a (caddr pair))
                      (name-b (cadddr pair)))
                  (dolist (n set-a)
                    (when (member n set-b :test #'string=)
                      (error 'program-error
                             :format-control "DEFPACKAGE ~A: name ~A appears in both ~A and ~A"
                             :format-arguments (list pkg-name n name-a name-b)))))))
            ;; Check export vs intern disjointness
            (dolist (n export-names)
              (when (member n intern-names :test #'string=)
                (error 'program-error
                       :format-control "DEFPACKAGE ~A: name ~A appears in both :EXPORT and :INTERN"
                       :format-arguments (list pkg-name n))))
            ;; === End validation ===
            ;; Generate code
            ;; A package named in :USE / :IMPORT-FROM may be one of this
            ;; DEFPACKAGE's own local nicknames. It does not name a package
            ;; there, and this refuses it.
            ;;
            ;; Local nicknames belong to the package doing the reading:
            ;; FIND-PACKAGE resolves them against *PACKAGE*, which during a
            ;; DEFPACKAGE is whatever package the form is read in, never the one
            ;; being defined. A nickname declared on the package this form is
            ;; read in therefore DOES work in these clauses -- in SBCL as well --
            ;; and only the form's own nicknames do not.
            ;;
            ;; Resolving them here instead would work, and dotcl did for a while.
            ;; It was dropped because the difference is invisible: the source is
            ;; accepted by every implementation that has local nicknames and
            ;; means something else in this one. What it buys is an abbreviation
            ;; in the same form that declares it -- convenience for a program,
            ;; not something a library should have to be written against.
            ;; The expansion is data plus one call: %DEFPACKAGE-RUN does at load
            ;; time what the clauses say, in the order below. Spelling each
            ;; clause out as code made a package with a thousand exports a
            ;; method of hundreds of kilobytes of IL, run once and JITted in
            ;; full every time the form was evaluated.
            (flet ((local-nickname-clash (name clause)
                     (let ((hit (assoc name local-nicknames :test #'string=)))
                       (when hit (list :clash name clause (cdr hit)))))
                   (import-clause (args clause)
                     ;; (car args) might be a list like (error ...) when all #+impl
                     ;; guards are stripped (metatilities-base pattern:
                     ;; #-(or sbcl ecl ...) (error ...)). Then there is no source
                     ;; package, and the names are imported from DOTCL-MOP.
                     (let* ((pkg-name-raw (car args))
                            ;; CLHS: a string designator is a string, symbol, OR
                            ;; character (ANSI DEFPACKAGE.8).
                            (pkg-name-valid (string-designator-p pkg-name-raw))
                            (from-pkg (when pkg-name-valid (string pkg-name-raw)))
                            (raw-syms (if pkg-name-valid (cdr args) args))
                            (sym-names (mapcar #'string
                                               (remove-if-not #'string-designator-p
                                                              raw-syms))))
                       (if pkg-name-valid
                           (list :from from-pkg sym-names clause)
                           (list :mop sym-names)))))
            (let ((uses nil) (exports nil) (imports nil) (shadows nil)
                  (nicknames nil) (interns nil) (shadowing-imports nil)
                  (local-nickname-pairs nil) (docs nil))
              (dolist (option options)
                (when (consp option)
                  (let ((key (car option))
                        (args (cdr option)))
                    (cond
                      ((eq key :documentation)
                       ;; CLHS 11.2.13: the string becomes the package's
                       ;; documentation. SBCL's genesis copies each target
                       ;; package's docstring from the host package of the same
                       ;; name, so dropping it here loses it in the built image.
                       (when (stringp (car args))
                         (push (car args) docs)))
                      ((eq key :use)
                       ;; The name string is passed as it is, so that the runtime
                       ;; (Runtime.PackageUse -> ResolvePackage) reports a missing
                       ;; package by its actual name.
                       (dolist (u args)
                         (push (or (local-nickname-clash (string u) ":USE")
                                   (string u))
                               uses)))
                      ((eq key :export)
                       (dolist (s args) (push (string s) exports)))
                      ((eq key :import-from)
                       (push (or (and (string-designator-p (car args))
                                      (local-nickname-clash (string (car args))
                                                            ":IMPORT-FROM"))
                                 (import-clause args ":IMPORT-FROM"))
                             imports))
                      ((eq key :shadow)
                       (dolist (s args) (push (string s) shadows)))
                      ((eq key :intern)
                       (dolist (s args) (push (string s) interns)))
                      ((eq key :shadowing-import-from)
                       (push (or (and (string-designator-p (car args))
                                      (local-nickname-clash (string (car args))
                                                            ":SHADOWING-IMPORT-FROM"))
                                 (import-clause args ":SHADOWING-IMPORT-FROM"))
                             shadowing-imports))
                      ((eq key :nicknames)
                       (dolist (n args)
                         (unless (string= (string n) pkg-name)
                           (push (string n) nicknames))))
                      ((eq key :local-nicknames)
                       (dolist (pair args)
                         (push (cons (string (car pair)) (string (cadr pair)))
                               local-nickname-pairs)))))))
              (let ((inner (%defpackage-expansion
                            (list pkg-name
                                     ;; Checked in this order: the reverse of
                                     ;; the :NICKNAMES clauses, as before.
                                     nickname-strings
                                     (nreverse nicknames)
                                     ;; Local nicknames are installed before the
                                     ;; clauses that name packages: they belong
                                     ;; to the package being defined, and the
                                     ;; package object has to carry them while
                                     ;; the rest of the form runs.
                                     (nreverse local-nickname-pairs)
                                     (nreverse shadows)
                                     (nreverse shadowing-imports)
                                     (nreverse uses)
                                     (nreverse imports)
                                     (nreverse interns)
                                     (nreverse exports)
                                     (nreverse docs)))))
                ;; In compile-file mode, wrap with eval-when so macrolet-expanded
                ;; defpackage forms are evaluated at compile time (CLHS 3.2.3.1).
                (if *compile-file-mode*
                    `(eval-when (:compile-toplevel :load-toplevel :execute) ,inner)
                    inner))))))))

;; While cross-compiling, the core's own DEFPACKAGE runs before %DEFPACKAGE-RUN
;; is defined, so it is spelled out as code. Only the clauses the core uses are
;; supported there.
(defun %defpackage-expansion (spec)
  (if (not *cross-compiling*)
      `(%defpackage-run ',spec)
      (destructuring-bind (pkg-name nickname-checks nicknames local-nicknames shadows
                           shadowing-imports uses imports interns exports docs)
          spec
        (when (or nickname-checks nicknames local-nicknames shadowing-imports imports
                  docs (some #'consp uses))
          (error "DEFPACKAGE ~A: only :USE, :SHADOW, :INTERN and :EXPORT are supported ~
while cross-compiling" pkg-name))
        (let ((pkg-var (gensym "PKG")))
          `(let ((,pkg-var (%make-package ,pkg-name)))
             ,@(mapcar (lambda (s) `(%package-shadow ,pkg-var ,s)) shadows)
             ,@(mapcar (lambda (u) `(%package-use ,pkg-var ,u)) uses)
             ,@(mapcar (lambda (s) `(intern ,s ,pkg-var)) interns)
             ,@(mapcar (lambda (s) `(%package-export ,pkg-var (intern ,s ,pkg-var))) exports)
             ,pkg-var)))))

(defun %defpackage-clash (pkg-name clash)
  "Signal the error for a package named in a DEFPACKAGE clause that is one of the
   form's own local nicknames. CLASH is (:CLASH name clause actual-package)."
  (destructuring-bind (name clause actual) (cdr clash)
    (error 'simple-package-error
           :package name
           :format-control
           "DEFPACKAGE ~A: ~A in ~A is a package-local nickname of ~
~A declared by this very form, and a local nickname does not name a package in a ~
DEFPACKAGE clause (it resolves against *PACKAGE*, which is not the package being ~
defined). Write ~A here, or declare the nickname on the package this form is read in."
           :format-arguments (list pkg-name name clause actual actual))))

(defun %defpackage-import-clause (pkg pkg-name clause shadowing)
  "One :IMPORT-FROM (SHADOWING NIL) or :SHADOWING-IMPORT-FROM clause of a
   DEFPACKAGE, as data: (:FROM package names clause-name), (:MOP names) when the
   package position held no string designator, or (:CLASH ...)."
  (flet ((take (sym)
           (if shadowing
               (%shadowing-import sym pkg)
               (%package-import pkg sym))))
    (case (car clause)
      (:clash (%defpackage-clash pkg-name clause))
      (:mop
       (let ((mop (find-package "DOTCL-MOP")))
         (when mop
           (dolist (sym-name (cadr clause))
             (multiple-value-bind (sym ok) (find-symbol sym-name mop)
               (when ok (take sym)))))))
      (t
       (destructuring-bind (from-pkg sym-names clause-name) (cdr clause)
         (let ((src (find-package from-pkg)))
           (cond
             (src
              (dolist (sym-name sym-names)
                (multiple-value-bind (sym status) (find-symbol sym-name src)
                  (if status
                      (take sym)
                      (restart-case
                          (error 'simple-package-error
                                 :package from-pkg
                                 :format-control "DEFPACKAGE: symbol ~A not found in package ~A"
                                 :format-arguments (list sym-name from-pkg))
                        (continue ()
                          :report "Skip importing this symbol."
                          nil))))))
             ;; Source package missing, and the name in the package position is
             ;; itself a MOP symbol: the real package name was a #+sbcl #:sb-mop
             ;; / #+ecl #:clos guard that the reader stripped, so what is left is
             ;; the first SYMBOL of the list standing in for it. Import it and
             ;; the rest from DOTCL-MOP.
             ((find-symbol from-pkg (find-package "DOTCL-MOP"))
              (let ((mop (find-package "DOTCL-MOP")))
                (multiple-value-bind (sym ok) (find-symbol from-pkg mop)
                  (when ok (take sym)))
                (dolist (sym-name sym-names)
                  (multiple-value-bind (sym ok) (find-symbol sym-name mop)
                    (when ok (take sym))))))
             (t
              ;; A package that simply is not there: a typo, or a package the
              ;; user meant to load first.
              (restart-case
                  (error 'simple-package-error
                         :package from-pkg
                         :format-control "DEFPACKAGE: ~A package ~A does not exist"
                         :format-arguments (list clause-name from-pkg))
                (continue ()
                  :report (lambda (s) (format s "Skip this ~A clause." clause-name))
                  nil))))))))))

(defun %defpackage-snapshot (pkg)
  "What DEFPACKAGE may change in the existing package PKG, to put back if the form fails:
   (USE-LIST NICKNAMES LOCAL-NICKNAMES PRESENT), PRESENT being (SYMBOL . EXTERNALP) for
   each symbol present in PKG."
  (let ((present '()))
    (do-symbols (sym pkg)
      (multiple-value-bind (found status) (find-symbol (symbol-name sym) pkg)
        (when (and (eq found sym) (member status '(:internal :external)))
          (push (cons sym (eq status :external)) present))))
    (list (copy-list (package-use-list pkg))
          (copy-list (package-nicknames pkg))
          (copy-list (package-local-nicknames pkg))
          present)))

(defun %defpackage-rollback (pkg snapshot)
  "Put the existing package PKG back as SNAPSHOT recorded it, after a DEFPACKAGE form
   that changed it failed part of the way."
  (destructuring-bind (use-list nicknames local-nicknames present) snapshot
    ;; Symbols the form added go; ones it displaced come back; export states are restored.
    (let ((old (make-hash-table :test 'eq)))
      (dolist (entry present) (setf (gethash (car entry) old) t))
      (let ((added '()))
        (do-symbols (sym pkg)
          (multiple-value-bind (found status) (find-symbol (symbol-name sym) pkg)
            (when (and (eq found sym) (member status '(:internal :external))
                       (not (gethash sym old)))
              (push sym added))))
        (dolist (sym added) (ignore-errors (unintern sym pkg))))
      (dolist (entry present)
        (let ((sym (car entry)))
          (multiple-value-bind (found status) (find-symbol (symbol-name sym) pkg)
            (unless (and (eq found sym) (member status '(:internal :external)))
              (ignore-errors (shadowing-import sym pkg)))
            (multiple-value-bind (found2 status2) (find-symbol (symbol-name sym) pkg)
              (when (eq found2 sym)
                (cond ((and (cdr entry) (not (eq status2 :external)))
                       (ignore-errors (export sym pkg)))
                      ((and (not (cdr entry)) (eq status2 :external))
                       (ignore-errors (unexport sym pkg))))))))))
    (let ((now (package-use-list pkg)))
      (dolist (u now)
        (unless (member u use-list) (ignore-errors (unuse-package u pkg))))
      (dolist (u use-list)
        (unless (member u now) (ignore-errors (use-package u pkg)))))
    (unless (equal (sort (copy-list (package-nicknames pkg)) #'string<)
                   (sort (copy-list nicknames) #'string<))
      (ignore-errors (rename-package pkg (package-name pkg) nicknames)))
    (dolist (entry (package-local-nicknames pkg))
      (unless (member entry local-nicknames :test #'equal)
        (ignore-errors (remove-package-local-nickname (car entry) pkg))))
    (dolist (entry local-nicknames)
      (unless (member entry (package-local-nicknames pkg) :test #'equal)
        (ignore-errors (add-package-local-nickname (car entry) (cdr entry) pkg))))
    pkg))

(defun %defpackage-run (spec)
  "Define the package SPEC describes: what a DEFPACKAGE form expands to. SPEC is
   (name nickname-checks nicknames local-nicknames shadows shadowing-imports uses
   imports interns exports docs), built by the DEFPACKAGE macro.

   A form that fails leaves nothing behind: a package it made is deleted again, and one
   it redefined is put back as it was (SBCL checks the whole form first and changes
   nothing; the package a failed form left half done would otherwise be what the next
   evaluation of the corrected form starts from)."
  (destructuring-bind (pkg-name nickname-checks nicknames local-nicknames shadows
                       shadowing-imports uses imports interns exports docs)
      spec
    (let* ((existing (find-package pkg-name))
           (pkg (%make-package pkg-name))
           (snapshot (and existing (%defpackage-snapshot pkg)))
           (done nil))
      (unwind-protect
           (progn
             (dolist (n nickname-checks)
               (let ((other (find-package n)))
                 (when (and other (not (eq other pkg)))
                   (error 'simple-package-error
                          :package n
                          :format-control "DEFPACKAGE ~A: nickname ~A conflicts with existing package"
                          :format-arguments (list pkg-name n)))))
             ;; Redefining a package replaces its nicknames: one the new form does not list goes.
             (let ((old (package-nicknames pkg)))
               (when (set-difference old nicknames :test #'string=)
                 (rename-package pkg (package-name pkg) nicknames)))
             (dolist (n nicknames) (%package-nickname pkg n))
             (dolist (pair local-nicknames) (%add-local-nickname (car pair) (cdr pair) pkg))
             (dolist (s shadows) (%package-shadow pkg s))
             (dolist (c shadowing-imports) (%defpackage-import-clause pkg pkg-name c t))
             (dolist (u uses)
               (if (consp u)
                   (%defpackage-clash pkg-name u)
                   (%package-use pkg u)))
             (dolist (c imports) (%defpackage-import-clause pkg pkg-name c nil))
             (dolist (s interns) (intern s pkg))
             (dolist (s exports) (%package-export pkg (intern s pkg)))
             (dolist (d docs) (setf (documentation pkg t) d))
             (setf done t)
             pkg)
        (unless done
          (if existing
              (%defpackage-rollback pkg snapshot)
              (ignore-errors (delete-package pkg))))))))

;;; --- do-symbols / do-external-symbols ---

(setf (gethash 'do-symbols *macros*)
      (lambda (form)
        ;; (do-symbols (var package-form &optional result) body...)
        (%check-iteration-clause form 1 3 "package-form")
        (let* ((var-clause (cadr form))
               (var (car var-clause))
               (pkg-form (if (cdr var-clause) (cadr var-clause) '*package*))
               (result-form (caddr var-clause))
               (body (cddr form))
               (list-var (gensym "SYMS")))
          `(let ((,list-var (%package-all-symbols ,pkg-form)))
             (dolist (,var ,list-var ,result-form)
               ,@body)))))

(setf (gethash 'do-external-symbols *macros*)
      (lambda (form)
        ;; (do-external-symbols (var package-form &optional result) body...)
        (%check-iteration-clause form 1 3 "package-form")
        (let* ((var-clause (cadr form))
               (var (car var-clause))
               (pkg-form (if (cdr var-clause) (cadr var-clause) '*package*))
               (result-form (caddr var-clause))
               (body (cddr form))
               (list-var (gensym "SYMS")))
          `(let ((,list-var (%package-external-symbols ,pkg-form)))
             (dolist (,var ,list-var ,result-form)
               ,@body)))))

(setf (gethash 'do-all-symbols *macros*)
      (lambda (form)
        ;; (do-all-symbols (var &optional result) body...)
        ;; Iterate over all symbols in all packages (present symbols only, no inherited duplicates)
        (%check-iteration-clause form 1 2 "result-form")
        (let* ((var-clause (cadr form))
               (var (car var-clause))
               (result-form (cadr var-clause))
               (body (cddr form))
               ;; Separate declarations from body
               (decls nil)
               (real-body body)
               (pkg-var (gensym "PKG"))
               (pkgs-var (gensym "PKGS"))
               (syms-var (gensym "SYMS"))
               (loop-tag (gensym "LOOP"))
               (end-tag (gensym "END")))
          ;; Extract leading declarations
          (loop while (and real-body
                          (consp (car real-body))
                          (eq (caar real-body) 'declare))
                do (push (car real-body) decls)
                   (setq real-body (cdr real-body)))
          (setq decls (nreverse decls))
          `(block nil
             (let* ((,pkgs-var (list-all-packages))
                    (,pkg-var ,pkgs-var)
                    (,syms-var nil)
                    (,var nil))
               (declare (ignorable ,var))
               ,@decls
               (tagbody
                 ,loop-tag
                 (when (null ,syms-var)
                   (when (null ,pkg-var) (go ,end-tag))
                   (setq ,syms-var (%package-all-symbols (car ,pkg-var)))
                   (setq ,pkg-var (cdr ,pkg-var))
                   (go ,loop-tag))
                 (setq ,var (car ,syms-var))
                 (setq ,syms-var (cdr ,syms-var))
                 ,@real-body
                 (go ,loop-tag)
                 ,end-tag)
               ;; CLHS: result-form is evaluated with var bound to NIL.
               (setq ,var nil)
               ,result-form)))))

;;; --- with-package-iterator ---

(setf (gethash 'with-package-iterator *macros*)
      (lambda (form)
        (%check-with-iterator-form form)
        ;; (with-package-iterator (name pkg-list-form &rest sym-types) body...)
        (let* ((iter-spec (cadr form))
               (name (car iter-spec))
               (pkg-list-form (cadr iter-spec))
               (sym-types (cddr iter-spec))
               (body (cddr form))
               (entries-var (gensym "ENTRIES"))
               (rest-var (gensym "REST")))
          (if (null sym-types)
              `(error 'program-error)
              `(let* ((,entries-var (%collect-package-iterator-entries
                                     ,pkg-list-form
                                     (list ,@sym-types)))
                      (,rest-var ,entries-var))
                 (flet ((,name ()
                          (if (null ,rest-var)
                              nil
                              (let ((entry (car ,rest-var)))
                                (setq ,rest-var (cdr ,rest-var))
                                (values t (car entry) (cadr entry) (caddr entry))))))
                   ,@body))))))

;;; --- declaim ---

(setf (gethash 'declaim *macros*)
      (lambda (form)
        ;; CLHS: (declaim decl...) == (eval-when (:compile-toplevel :load-toplevel :execute) (proclaim 'decl) ...)
        ;; compile-form also handles declaim directly for compile-time special tracking.
        `(eval-when (:compile-toplevel :load-toplevel :execute)
           ,@(mapcar (lambda (decl) `(proclaim ',decl)) (cdr form)))))

(setf (gethash 'define-compiler-macro *macros*)
      (lambda (form)
        ;; (define-compiler-macro name lambda-list body...)
        ;; Generates a runtime registration call so COMPILER-MACRO-FUNCTION can retrieve it.
        (let* ((name (cadr form))
               (lambda-list (caddr form))
               (raw-body (%doc-first (cdddr form)))
               (has-docstring (and (consp raw-body)
                                   (stringp (car raw-body))
                                   (cdr raw-body)))
               (docstring (when has-docstring (car raw-body)))
               (body (if has-docstring (cdr raw-body) raw-body))
               (whole-sym (gensym "WHOLE"))
               (env-sym (gensym "ENV"))
               ;; Extract &whole var if present
               (whole-var (when (and (consp lambda-list) (eq (car lambda-list) '&whole))
                            (cadr lambda-list)))
               (rest-ll (if whole-var (cddr lambda-list) lambda-list))
               ;; Strip &environment (not valid in destructuring-bind)
               (env-var nil)
               (clean-ll (let ((result nil) (ll rest-ll))
                           (loop while ll do
                             (cond ((eq (car ll) '&environment)
                                    (setq env-var (cadr ll))
                                    (setq ll (cddr ll)))
                                   (t (push (car ll) result)
                                      (setq ll (cdr ll)))))
                           (nreverse result)))
               ;; IGNORE / IGNORABLE of the &WHOLE and &ENVIRONMENT variables name
               ;; bindings made outside the DESTRUCTURING-BIND these declarations
               ;; end up in (both are already declared ignorable where bound), so
               ;; they would be reported as declarations of unknown variables.
               (decls (mapcar (lambda (decl)
                                (cons 'declare
                                      (mapcar (lambda (spec)
                                                (if (and (consp spec)
                                                         (member (car spec) '(ignore ignorable)))
                                                    (cons (car spec)
                                                          (remove-if (lambda (v)
                                                                       (and v (or (eq v whole-var)
                                                                                  (eq v env-var))))
                                                                     (cdr spec)))
                                                    spec))
                                              (cdr decl))))
                              (nth-value 0 (extract-declarations body))))
               (forms (nth-value 1 (extract-declarations body)))
               ;; &environment binding
               (wrapped-body (if env-var
                                 `((let ((,env-var (or ,env-sym (%reify-macro-environment))))
                                     (declare (ignorable ,env-var))
                                     ,@forms))
                                 forms))
               ;; Implicit block named after the function (CLHS: same as defmacro)
               ;; Use (symbolp name) to get the block name; (setf foo) names use car
               (block-name (if (consp name) (cadr name) name))
               (block-wrapped-body `(,@decls (block ,block-name ,@wrapped-body)))
               ;; A (FUNCALL #'NAME . args) form is destructured on ARGS, not on
               ;; (#'NAME . args); &WHOLE still gets the whole form (CLHS 3.2.2.1.3).
               (args-form `(if (and (eq (car ,whole-sym) 'funcall)
                                    (consp (cdr ,whole-sym))
                                    (consp (cadr ,whole-sym))
                                    (eq (car (cadr ,whole-sym)) 'function))
                               (cddr ,whole-sym)
                               (cdr ,whole-sym)))
               (expander-form
                 (if whole-var
                     `(lambda (,whole-sym ,env-sym)
                        ,@(unless env-var `((declare (ignore ,env-sym))))
                        (let ((,whole-var ,whole-sym))
                          (declare (ignorable ,whole-var))
                          (destructuring-bind ,clean-ll ,args-form
                            ,@block-wrapped-body)))
                     `(lambda (,whole-sym ,env-sym)
                        ,@(unless env-var `((declare (ignore ,env-sym))))
                        (destructuring-bind ,clean-ll ,args-form
                          ,@block-wrapped-body)))))
          `(progn
             ,@(when *cross-compiling*
                 `((eval-when (:compile-toplevel)
                     (%register-compiler-macro-rt ',name ,expander-form))))
             (%register-compiler-macro-rt ',name ,expander-form)
             ,@(when docstring
                 `((funcall #'(setf documentation) ,docstring ',name 'compiler-macro)))
             ',name))))

;;; --- define-method-combination ---

(defun %em-arguments-rename (ll)
  "Rename the variables of the :ARGUMENTS lambda list LL of a long-form
   DEFINE-METHOD-COMBINATION to fresh uninterned symbols. Returns three values:
   the variable names in order, the fresh symbols in the same order, and the
   renamed lambda list (initforms rewritten to refer to the fresh symbols)."
  (let ((alist nil) (out nil) (state :req))
    (flet ((ren (v)
             (let ((g (make-symbol (symbol-name v))))
               (push (cons v g) alist)
               g))
           (sub (form) (sublis alist form)))
      (loop while (consp ll) do
        (let ((x (pop ll)))
          (cond
            ((member x lambda-list-keywords) (setf state x) (push x out))
            ((eq state '&whole) (push (ren x) out) (setf state :req))
            ((member state '(:req &rest &body)) (push (ren x) out))
            ((eq state '&optional)
             (if (consp x)
                 (let* ((init (sub (cadr x)))
                        (g (ren (car x))))
                   (push `(,g ,init ,@(when (cddr x) (list (ren (caddr x))))) out))
                 (push (ren x) out)))
            ((eq state '&key)
             (let* ((spec (if (consp x) x (list x)))
                    (vpart (car spec))
                    (kw (if (consp vpart)
                            (car vpart)
                            (intern (symbol-name vpart) "KEYWORD")))
                    (v (if (consp vpart) (cadr vpart) vpart))
                    (init (sub (cadr spec)))
                    (g (ren v)))
               (push `((,kw ,g) ,init ,@(when (cddr spec) (list (ren (caddr spec)))))
                     out)))
            ((eq state '&aux)
             (if (consp x)
                 (let* ((init (sub (cadr x)))
                        (g (ren (car x))))
                   (push (list g init) out))
                 (push (ren x) out)))
            (t (push x out))))))
    (setf alist (nreverse alist))
    (values (mapcar #'car alist) (mapcar #'cdr alist) (nreverse out))))

(defun %em-arguments-info (ll)
  "Load-time data for the :ARGUMENTS option: (ARGS-VAR BINDINGS FRESH-VARS).
   The effective method is a function of ARGS-VAR (the generic function's
   arguments as a list) that binds BINDINGS around the form; the body function
   receives FRESH-VARS as the forms its :ARGUMENTS variables stand for."
  (multiple-value-bind (vars fresh renamed) (%em-arguments-rename ll)
    (declare (ignore vars))
    (let ((args-var (make-symbol "EM-ARGS"))
          (n-req 0) (n-opt 0) (state :req))
      (dolist (x ll)
        (cond ((eq state '&whole) (setf state :req))
              ((member x lambda-list-keywords) (setf state x))
              ((eq state :req) (incf n-req))
              ((eq state '&optional) (incf n-opt))))
      (list args-var
            (if ll (%db-bindings renamed args-var nil) nil)
            fresh
            (list n-req n-opt)
            ;; The variable of &WHOLE: it stands for all the generic function's arguments
            ;; (CLHS define-method-combination), not for the sections the other
            ;; parameters name.
            (and (eq (car renamed) '&whole) (symbolp (cadr renamed)) (cadr renamed))))))

(defun %em-gf-section-counts (gf)
  "The numbers of required and optional parameters of the generic function GF."
  (let ((n-req 0) (n-opt 0) (state :req))
    (dolist (x (if gf (generic-function-lambda-list gf) nil))
      (cond ((member x lambda-list-keywords) (setf state x))
            ((eq state :req) (incf n-req))
            ((eq state '&optional) (incf n-opt))))
    (values n-req n-opt)))

(defun %em-normalize-args (args gf-req gf-opt arg-req arg-opt)
  "The arguments ARGS of a generic function laid out for the :ARGUMENTS lambda list of
   a method combination (CLHS define-method-combination): required parameters map to
   required, optional to optional, and &rest / &key to what follows the generic
   function's optional parameters, whatever the two lambda lists' own sizes."
  (let* ((req (subseq args 0 (min gf-req (length args))))
         (more (nthcdr gf-req args))
         (opt (subseq more 0 (min gf-opt (length more))))
         (restsec (nthcdr gf-opt more)))
    (flet ((fit (l n pad) (let ((l (subseq l 0 (min n (length l)))))
                            (if pad (append l (make-list (- n (length l)))) l))))
      (append (fit req arg-req nil)
              (fit opt arg-opt (and restsec t))
              restsec))))

(defun %em-method-form (x cm-args)
  (if (and (consp x) (eq (car x) 'make-method))
      `(%make-method-rt (lambda (&rest ,cm-args)
                          (declare (ignorable ,cm-args))
                          ,(cadr x)))
      `',x))

(defun %compile-effective-method (form info &optional gf)
  "Turn an effective method FORM into a function of the generic function's
   arguments. CALL-METHOD and MAKE-METHOD are local macros of the form
   (CLHS 7.6.6.2); INFO is what %EM-ARGUMENTS-INFO returned, or NIL."
  (let* ((args-var (or (first info) (make-symbol "EM-ARGS")))
         (bindings (second info))
         (cm-args (make-symbol "CM-ARGS"))
         (sizes (fourth info)))
    ;; EVAL rather than COMPILE: a runtime built without the emitter has no
    ;; COMPILE, and its evaluator runs the form instead.
    (eval
             `#'(lambda (&rest ,args-var)
                (declare (ignorable ,args-var))
                (let ((,cm-args ,args-var))
                 (declare (ignorable ,cm-args))
                 (let* (,@(when (and bindings sizes gf)
                            (multiple-value-bind (gr go) (%em-gf-section-counts gf)
                              `((,args-var (%em-normalize-args ,args-var ,gr ,go
                                                               ,(first sizes) ,(second sizes))))))
                        ,@bindings
                        ,@(when (fifth info) `((,(fifth info) ,cm-args))))
                  (declare (ignorable ,@(mapcar (lambda (b) (if (consp b) (car b) b))
                                                bindings)))
                  (progn
                    (macrolet ((call-method (method &optional next-methods)
                                 (list '%call-method-rt
                                       (%em-method-form method ',cm-args)
                                       (cons 'list
                                             (mapcar (lambda (n) (%em-method-form n ',cm-args))
                                                     next-methods))
                                       ',cm-args))
                               (make-method (form)
                                 (declare (ignore form))
                                 (error "MAKE-METHOD is only valid inside CALL-METHOD")))
                      ,form))))))))

(defun %check-define-method-combination-syntax (form)
  "Signal a PROGRAM-ERROR for a malformed DEFINE-METHOD-COMBINATION FORM: a short form whose
   options are not a property list of :DOCUMENTATION (a string), :IDENTITY-WITH-ONE-ARGUMENT and
   :OPERATOR, or a long form whose :GENERIC-FUNCTION option is not exactly one symbol."
  (flet ((bad (what)
           (error 'program-error
                  :format-control "DEFINE-METHOD-COMBINATION: ~A in ~S"
                  :format-arguments (list what form))))
    (let ((rest (cddr form)))
      (if (and rest (listp (car rest)) (cdr rest) (listp (cadr rest)) (not (keywordp (car rest))))
          (dolist (item (cddr rest))
            (when (and (consp item) (eq (car item) :generic-function)
                       (not (and (consp (cdr item)) (null (cddr item))
                                 (cadr item) (symbolp (cadr item)))))
              (bad "the :GENERIC-FUNCTION option takes exactly one symbol")))
          (progn
            (unless (and (listp rest) (null (cdr (last rest))) (evenp (length rest)))
              (bad "the options are not a property list"))
            (loop for (key value) on rest by #'cddr
                  do (unless (member key '(:documentation :identity-with-one-argument :operator))
                       (bad (format nil "unknown option ~S" key)))
                     (when (and (eq key :documentation) (not (stringp value)))
                       (bad "the documentation is not a string"))))))))

(setf (gethash 'define-method-combination *macros*)
      (lambda (form)
        ;; Detect long form: (define-method-combination name lambda-list (method-group-spec*) ...)
        ;; Short form: (define-method-combination name &key operator identity-with-one-argument documentation)
        ;; Long form is detected when the third element is a list (lambda-list)
        ;; and the fourth element is a list of lists (method-group-specs)
        (let ((name (cadr form))
              (rest (cddr form)))
          (%check-define-method-combination-syntax form)
          ;; Check for long form: rest starts with a list (lambda-list) followed by a list of lists
          (if (and rest (listp (car rest))
                   (cdr rest) (listp (cadr rest))
                   ;; Distinguish from short form keyword args: if first element is a keyword, it's short form
                   (not (keywordp (car rest))))
              ;; === Long form ===
              (let* ((lambda-list (car rest))
                     (group-specs-raw (cadr rest))
                     (body-and-options (%doc-first (cddr rest)))
                     ;; Skip declarations and :arguments/:generic-function options
                     (body nil)
                     (arguments-lambda-list nil)
                     (gf-var nil)
                     (doc (and (stringp (car body-and-options)) (cdr body-and-options)
                               (pop body-and-options))))
                ;; Parse body: skip (declare ...) and (:arguments ...) and (:generic-function ...)
                (dolist (item body-and-options)
                  (cond
                    ((and (consp item) (eq (car item) 'declare)) nil) ;; skip declarations
                    ((and (consp item) (eq (car item) :arguments))
                     (setf arguments-lambda-list (cdr item)))
                    ((and (consp item) (eq (car item) :generic-function))
                     (setf gf-var (cadr item)))
                    (t (push item body))))
                (setf body (nreverse body))
                ;; Build group specs as a list: ((name pattern... :order val :required val) ...)
                (let ((spec-forms nil))
                  (dolist (gs group-specs-raw)
                    (when (consp gs)
                      (let* ((gs-name (car gs))
                             (gs-rest (cdr gs))
                             ;; One or more qualifier patterns (or a predicate
                             ;; name), then the options.
                             (qual-pats (loop while (and (consp gs-rest)
                                                         (not (member (car gs-rest)
                                                                      '(:order :required :description))))
                                              collect (pop gs-rest)))
                             (qual-pats (or qual-pats '(*)))
                             (gs-options gs-rest)
                             ;; Parse options
                             (order :most-specific-first)
                             (required nil))
                        (do ((opts gs-options (cddr opts)))
                            ((null opts))
                          (let ((k (car opts))
                                (v (cadr opts)))
                            (cond
                              ((eq k :order) (setf order v))
                              ((eq k :required) (setf required v))
                              ((eq k :description) nil)))) ;; ignore :description
                        (push `(list ',gs-name ,@(mapcar (lambda (p) `',p) qual-pats)
                                     :order ,order :required ,required)
                              spec-forms))))
                  (setf spec-forms (nreverse spec-forms))
                  ;; Build the body function
                  ;; The body function receives three args: mc-args-list, method-groups-list, gf-args-list
                  ;; It destructures mc-args via destructuring-bind, binds method-group vars via nth,
                  ;; and optionally destructures gf-args via the :arguments lambda list
                  (let ((group-names (mapcar #'car group-specs-raw))
                        (mc-args-var (gensym "MC-ARGS"))
                        (groups-var (gensym "GROUPS"))
                        (gf-obj-var (gensym "GF"))
                        (arg-forms-var (gensym "ARG-FORMS"))
                        (arguments-vars (%em-arguments-rename arguments-lambda-list))
                        (spec-args-var (gensym "SPEC-ARGS")))
                    `(progn
                       (%register-long-method-combination
                        ,(string name)
                        ;; spec-function: (mc-args-list) -> spec-list, with lambda-list vars bound
                        (lambda (,spec-args-var)
                          (destructuring-bind ,lambda-list ,spec-args-var
                            (list ,@spec-forms)))
                        ;; body-function: (mc-args-list groups gf arg-forms)
                        ;; -> effective method form. The :ARGUMENTS variables
                        ;; are bound to FORMS (symbols the effective method
                        ;; binds to the actual arguments), not to values, so
                        ;; the form only depends on the method groups.
                        (lambda (,mc-args-var ,groups-var ,gf-obj-var ,arg-forms-var)
                          (declare (ignorable ,gf-obj-var ,arg-forms-var))
                          (destructuring-bind ,lambda-list ,mc-args-var
                            (let ,(let ((idx -1))
                                   (mapcar (lambda (gn)
                                             (setf idx (1+ idx))
                                             `(,gn (nth ,idx ,groups-var)))
                                           group-names))
                              (let (,@(let ((idx -1))
                                        (mapcar (lambda (v)
                                                  (setf idx (1+ idx))
                                                  `(,v (nth ,idx ,arg-forms-var)))
                                                arguments-vars))
                                    ,@(when gf-var `((,gf-var ,gf-obj-var))))
                                (declare (ignorable ,@arguments-vars ,@(when gf-var (list gf-var))))
                                ,@body))))
                        (%em-arguments-info ',arguments-lambda-list)
                        ',name)
                       ,@(when doc
                           `((funcall #'(setf documentation) ,doc ',name 'method-combination)))
                       ',name))))
              ;; === Short form ===
              (let ((operator nil)
                    (identity-with-one-arg nil)
                    (doc nil))
                ;; Parse keyword arguments
                (do ((args rest (cddr args)))
                    ((null args))
                  (let ((key (car args))
                        (val (cadr args)))
                    (cond
                      ((eq key :operator) (setf operator val))
                      ((eq key :identity-with-one-argument) (setf identity-with-one-arg val))
                      ((eq key :documentation) (setf doc val)))))
                ;; Default operator is the name itself
                (unless operator (setf operator name))
                `(progn
                   (%register-method-combination ,(string name) ,(string operator) ,identity-with-one-arg ',operator ',name)
                   ,@(when doc
                       `((funcall #'(setf documentation) ,doc ',name 'method-combination)))
                   ',name))))))

;;; --- in-package ---

(setf (gethash 'in-package *macros*)
      (lambda (form)
        ;; (in-package name)
        ;; At compile-time: switch *package*
        ;; At load-time: set *package* to named package
        (let ((name (string (cadr form))))
          ;; Side-effect at compile time: look up the package
          ;; (This is a simplified version - real CL does compile-time switch)
          `(let ((pkg (find-package ,name)))
             (unless pkg
               (error 'simple-package-error :package ,name
                      :format-control "No package named ~S exists."
                      :format-arguments (list ,name)))
             (setq *package* pkg)
             pkg))))

;;; --- with-open-stream ---

(setf (gethash 'with-open-stream *macros*)
      (lambda (form)
        ;; (with-open-stream (var stream-expr) declaration* form*)
        (let* ((spec (cadr form))
               (var (car spec))
               (stream-expr (cadr spec))
               (body (cddr form)))
          (multiple-value-bind (decls real-body) (extract-declarations body)
            `(let ((,var ,stream-expr))
               ,@decls
               (unwind-protect
                 (progn ,@real-body)
                 (when ,var (close ,var))))))))

;;; --- with-open-file ---

(setf (gethash 'with-open-file *macros*)
      (lambda (form)
        (let ((spec (and (consp (cdr form)) (cadr form))))
          (unless (and (consp spec) (symbolp (car spec)) (consp (cdr spec)) (null (cdr (last spec)))
                       (evenp (length (cddr spec))))
            (error 'program-error :format-control "WITH-OPEN-FILE: malformed specification ~S"
                                  :format-arguments (list spec))))
        ;; (with-open-file (var path &rest options) declaration* form*)
        (let* ((spec (cadr form))
               (var (car spec))
               (path (cadr spec))
               (options (cddr spec))
               (body (cddr form)))
          (multiple-value-bind (decls real-body) (extract-declarations body)
            (let ((aborted (gensym "ABORT")))
              `(let ((,var (open ,path ,@options))
                     (,aborted t))
                 ,@decls
                 (unwind-protect
                   (multiple-value-prog1
                       (progn ,@real-body)
                     (setq ,aborted nil))
                   (when ,var (close ,var :abort ,aborted)))))))))

;;; --- with-output-to-string ---

(setf (gethash 'with-output-to-string *macros*)
      (lambda (form)
        (%check-with-string-stream-form form)
        ;; (with-output-to-string (var &optional string-form &key element-type) decl* form*)
        (let* ((spec (cadr form))
               (var (car spec))
               (rest-spec (cdr spec))
               (string-form nil)
               (element-type nil))
          ;; Parse optional string-form and keyword args from the spec
          (when rest-spec
            (let ((first (car rest-spec)))
              (cond
                ;; keyword arg directly (no string-form)
                ((and (symbolp first)
                      (let ((n (symbol-name first)))
                        (or (string= n "ELEMENT-TYPE")
                            (string= n ":ELEMENT-TYPE"))))
                 ;; first is :element-type keyword
                 (setq element-type (cadr rest-spec)))
                (t
                 ;; first is string-form
                 (setq string-form first)
                 ;; check for keyword args after string-form
                 (let ((kw-rest (cdr rest-spec)))
                   (loop
                     (when (null kw-rest) (return))
                     (let ((k (car kw-rest)))
                       (cond
                         ((and (symbolp k)
                               (let ((n (symbol-name k)))
                                 (or (string= n "ELEMENT-TYPE")
                                     (string= n ":ELEMENT-TYPE"))))
                          (setq element-type (cadr kw-rest))
                          (setq kw-rest (cddr kw-rest)))
                         (t (setq kw-rest (cddr kw-rest)))))))))))
          (multiple-value-bind (decls real-body) (extract-declarations (cddr form))
            ;; The stream is held in a variable of its own, so that a body that assigns VAR still
            ;; leaves the right stream to close and to take the string from.
            (let ((g (gensym "STREAM")))
              (if string-form
                  ;; String-form provided: write to existing string, return last body form value
                  ;; element-type must still be evaluated for side effects (CLHS: left-to-right)
                  ;; Evaluation order: string-form, then element-type
                  (if element-type
                      (let ((str-var (gensym "STR"))
                            (et-var (gensym "ET")))
                        `(let* ((,str-var ,string-form)
                                (,et-var ,element-type)
                                (,g (make-string-output-stream-to-string ,str-var))
                                (,var ,g))
                           (declare (ignore ,et-var))
                           ,@decls
                           (unwind-protect
                             (progn ,@real-body)
                             (close ,g))))
                      `(let* ((,g (make-string-output-stream-to-string ,string-form))
                              (,var ,g))
                         ,@decls
                         (unwind-protect
                           (progn ,@real-body)
                           (close ,g))))
                  ;; No string-form: create new stream, return accumulated string
                  `(let* ((,g (make-string-output-stream
                                 ,@(when element-type `(:element-type ,element-type))))
                          (,var ,g))
                     ,@decls
                     (unwind-protect
                       (progn ,@real-body
                              (get-output-stream-string ,g))
                       (close ,g)))))))))

;;; --- with-input-from-string ---

(setf (gethash 'with-input-from-string *macros*)
      (lambda (form)
        (%check-with-string-stream-form form)
        ;; (with-input-from-string (var string &key index start end) &body body)
        (let* ((spec (cadr form))
               (var (car spec))
               (str (cadr spec))
               (opts (cddr spec))
               (body (cddr form))
               (index-form nil)
               (start-form nil)
               (end-form nil))
          ;; Parse keyword args from spec
          (do ((o opts (cddr o)))
              ((null o))
            (let ((key (car o))
                  (val (cadr o)))
              (cond ((eq key :index) (setf index-form val))
                    ((eq key :start) (setf start-form val))
                    ((eq key :end)   (setf end-form val)))))
          ;; Build make-string-input-stream call
          (let ((stream-args (list str)))
            (when (or start-form end-form)
              (setf stream-args (append stream-args (list (or start-form 0))))
              (when end-form
                (setf stream-args (append stream-args (list end-form)))))
            (if index-form
                ;; The index counts from the start of the string, FILE-POSITION from :START.
                (let ((stream-var (gensym "STREAM"))
                      (str-var (gensym "STRING"))
                      (start-var (gensym "START")))
                  `(let* ((,str-var ,(car stream-args))
                          (,start-var ,(or start-form 0))
                          (,stream-var (make-string-input-stream ,str-var ,start-var ,@(cddr stream-args))))
                     (multiple-value-prog1
                       (let ((,var ,stream-var))
                         ,@body)
                       (setf ,index-form (+ ,start-var (file-position ,stream-var))))))
                `(let ((,var (make-string-input-stream ,@stream-args)))
                   ,@body))))))

;;; --- case / ecase / ccase ---

;;; The test of one CASE clause whose key is a list. A short list is a few EQL tests,
;;; which the compiler turns into inline comparisons; MEMBER with a :TEST function is a
;;; call through the function table on every evaluation, and a long list keeps it.
(defun %case-keys-test (keyvar keys)
  (cond ((null (cdr keys)) `(eql ,keyvar ',(car keys)))
        ((or (<= (length keys) 6)
         ;; Characters, small integers and symbols compare in one instruction each: a longer list of them
         ;; is still faster as inline tests than as a call of MEMBER (a JSON scanner's `(case c ((#\{ #\[ ...)))`).
         (and (<= (length keys) 24)
              (every (lambda (k) (or (characterp k) (typep k 'fixnum) (and (symbolp k) k))) keys)))
     `(or ,@(mapcar (lambda (k) `(eql ,keyvar ',k)) keys)))
        (t `(member ,keyvar '(,@keys) :test #'eql))))

(setf (gethash 'case *macros*)
      (lambda (form)
        ;; (case keyform (keys body...)...)
        ;; Per CL spec: nil as key-list means empty (no match possible)
        ;; Empty body in a matching clause returns nil
        (let ((keyvar (gensym "KEY"))
              (keyform (cadr form))
              (clauses (cddr form)))
          ;; T / OTHERWISE as the keys of a clause that is not the last one makes the later
          ;; clauses unreachable; SBCL reports the clause as bad.
          (loop for tail on clauses
                for clause = (car tail)
                when (and (cdr tail) (consp clause) (member (car clause) '(t otherwise) :test #'eq))
                  do (warn "Bad CASE clause:  ~S~%~A allowed as the key designator only in the final otherwise-clause, not in a normal-clause."
                           clause (car clause)))
          `(let ((,keyvar ,keyform))
             ,@(when (fixnum-typed-p keyform) `((declare (fixnum ,keyvar))))
             (cond
               ,@(remove nil
                   (mapcar (lambda (clause)
                             (let ((keys (car clause))
                                   (body (cdr clause)))
                               (let ((result (if (null body) '(nil) body)))
                                 (cond
                                   ((member keys '(t otherwise) :test #'eq)
                                    `(t ,@result))
                                   ((null keys)
                                    nil) ; empty key list: never matches
                                   ((consp keys)
                                    `(,(%case-keys-test keyvar keys) ,@result))
                                   (t
                                    `((eql ,keyvar ',keys) ,@result))))))
                           clauses)))))))

;;; Helper: collect all case clause keys (nil key = empty, consp key = list)
(defun %case-all-keys (clauses)
  (apply #'append
         (mapcar (lambda (c)
                   (let ((k (car c)))
                     (cond ((null k) '())
                           ((consp k) (coerce k 'list))
                           (t (list k)))))
                 clauses)))

;;; Helper: convert a case clause to a cond clause
(defun %case-to-cond (keyvar clause &optional wrap-return)
  (let* ((keys (car clause))
         (body (cdr clause))
         (result (if (null body) '(nil) body))
         (wrapped (if wrap-return `((return (progn ,@result))) result)))
    (cond
      ((null keys) nil)
      ((consp keys) `(,(%case-keys-test keyvar keys) ,@wrapped))
      (t `((eql ,keyvar ',keys) ,@wrapped)))))

(setf (gethash 'ecase *macros*)
      (lambda (form)
        (let ((keyvar (gensym "KEY"))
              (keyform (cadr form))
              (clauses (cddr form)))
          (let ((all-keys (%case-all-keys clauses)))
            `(let ((,keyvar ,keyform))
               (cond
                 ,@(remove nil (mapcar (lambda (c) (%case-to-cond keyvar c)) clauses))
                 (t (error 'type-error :datum ,keyvar
                           :expected-type '(member ,@all-keys)))))))))

(defun %check-keyplace (form)
  "Signal a PROGRAM-ERROR when the key place of the CCASE / CTYPECASE FORM is a constant: the
   STORE-VALUE restart has to store into it."
  (let ((place (cadr form)))
    (unless (or (consp place) (and (symbolp place) (not (constantp place))))
      (error 'program-error
             :format-control "~S: the key place must be a place, not ~S"
             :format-arguments (list (car form) place)))))

(setf (gethash 'ccase *macros*)
      (lambda (form)
        ;; ccase signals a correctable type-error with STORE-VALUE restart
        (%check-keyplace form)
        (let ((keyvar (gensym "KEY"))
              (keyform (cadr form))
              (clauses (cddr form)))
          (multiple-value-bind (temps vals stores setter getter)
              (%get-keyplace-expansion keyform)
            (let ((all-keys (%case-all-keys clauses)))
              `(let* (,@(mapcar #'list temps vals)
                      (,keyvar ,getter))
                 (loop
                   (cond
                     ,@(remove nil (mapcar (lambda (c) (%case-to-cond keyvar c t)) clauses))
                     (t (restart-case
                          (error 'type-error :datum ,keyvar
                                 :expected-type '(member ,@all-keys))
                          (store-value (new-val)
                            :report "Supply a new value"
                            (setf ,keyvar new-val)
                            (multiple-value-bind ,stores ,keyvar
                              ,setter))))))))))))

;;; --- prog1 / prog2 (ensure they exist) ---

;;; --- fresh-line --- (now compiled directly in cil-compiler.lisp)

;;; --- with-compilation-unit ---
(setf (gethash 'with-compilation-unit *macros*)
      (lambda (form)
        (let* ((options (cadr form))
               (body (cddr form))
               (override-form (and (listp options)
                                   (let ((pos (member :override options)))
                                     (if pos (cadr pos) nil)))))
          `(if (or ,override-form (zerop *compilation-unit-depth*))
               (let ((*compilation-unit-depth* 1)
                     (*deferred-compilation-warnings* '()))
                 (multiple-value-prog1 (progn ,@body)
                   (dolist (w (nreverse *deferred-compilation-warnings*))
                     (warn w))
                   ;; The names COMPILE-FILE found undefined while the unit was open.
                   (%flush-deferred-undefined)))
               (let ((*compilation-unit-depth* (1+ *compilation-unit-depth*)))
                 (progn ,@body))))))

;;; --- with-standard-io-syntax ---

(setf (gethash 'with-standard-io-syntax *macros*)
      (lambda (form)
        (let ((body (cdr form)))
          `(let ((*package* (find-package "CL-USER"))
                 (*print-array* t)
                 (*print-base* 10)
                 (*print-case* :upcase)
                 (*print-circle* nil)
                 (*print-escape* t)
                 (*print-gensym* t)
                 (*print-length* nil)
                 (*print-level* nil)
                 (*print-lines* nil)
                 (*print-miser-width* nil)
                 (*print-pretty* nil)
                 (*print-radix* nil)
                 (*print-readably* t)
                 (*print-right-margin* nil)
                 (*read-base* 10)
                 (*read-default-float-format* 'single-float)
                 (*read-eval* t)
                 (*read-suppress* nil)
                 (*readtable* (copy-readtable nil))
                 (*print-pprint-dispatch* (copy-pprint-dispatch nil)))
             ,@body))))

;;; --- multiple-value-setq (placeholder) ---

(defun %mv-setq-sink (vars form)
  "FORM, whose values (MULTIPLE-VALUE-SETQ VARS FORM) assigns, with the
   assignment moved into each VALUES form at its tails: through LET, LET*,
   PROGN, a BLOCK nothing returns from, IF and COND. A VALUES tail assigns its
   values from temporaries, another tail is a MULTIPLE-VALUE-SETQ of its own.
   :FAIL when a binding on the way names one of VARS, or no tail is a VALUES
   form (nothing to gain)."
  (let ((found nil))
    (labels ((mentions-var-p (x)
               (cond ((symbolp x) (member x vars :test #'eq))
                     ((and (consp x) (eq (car x) (quote quote))) nil)
                     ((consp x) (or (mentions-var-p (car x)) (mentions-var-p (cdr x))))))
             (fail () (return-from %mv-setq-sink :fail))
             (tail (f)
               (cond
                 ((and (consp f) (eq (car f) 'values) (listp (cdr f)))
                  (setf found t)
                  ;; The values past the variables are evaluated for effect only.
                  (let* ((n (max 1 (min (length vars) (length (cdr f)))))
                         (temps (loop repeat n collect (gensym "MVT"))))
                    `(let ,(loop for tmp in temps
                                 for i from 0
                                 collect (list tmp (nth i (cdr f))))
                       ,@(nthcdr n (cdr f))
                       (setq ,@(loop for v in vars
                                     for i from 0
                                     append (list v (if (< i (length (cdr f))) (nth i temps) nil))))
                       ,(car temps))))
                 ((and (consp f) (member (car f) '(let let*)) (consp (cdr f)) (listp (cadr f)))
                  (let ((names (mapcar (lambda (b) (if (consp b) (car b) b)) (cadr f)))
                        (body (cddr f)))
                    (when (intersection names vars) (fail))
                    (let ((decls (loop while (and (consp body) (consp (car body))
                                                  (eq (caar body) 'declare))
                                       collect (pop body))))
                      (when (or (null body) (mentions-var-p decls)) (fail))
                      `(,(car f) ,(cadr f) ,@decls ,@(butlast body) ,(tail (car (last body)))))))
                 ((and (consp f) (eq (car f) 'progn) (consp (cdr f)))
                  `(progn ,@(butlast (cdr f)) ,(tail (car (last f)))))
                 ((and (consp f) (eq (car f) 'block) (consp (cdr f)) (symbolp (cadr f))
                       (consp (cddr f)) (not (%block-returns-to-p (cadr f) (cddr f)))
                       (not (%may-exit-block-p (cadr f) (cddr f))))
                  `(block ,(cadr f) ,@(butlast (cddr f)) ,(tail (car (last f)))))
                 ((and (consp f) (eq (car f) 'block) (consp (cdr f)) (symbolp (cadr f))
                       (consp (cddr f)) (not (%block-returns-to-p (cadr f) (cddr f))))
                  ;; A macro in the body may expand into a RETURN-FROM of this block:
                  ;; the tail assigns and leaves through SKIP, and whatever leaves the
                  ;; block otherwise hands its values to the assignment around it.
                  (let ((skip (gensym "MVSKIP")))
                    `(progn
                       (block ,skip
                         (multiple-value-setq ,vars
                           (block ,(cadr f)
                             ,@(butlast (cddr f))
                             (return-from ,skip (progn ,(tail (car (last f))) nil)))))
                       ,(car vars))))
                 ((and (consp f) (eq (car f) 'if) (<= 3 (length f) 4))
                  `(if ,(second f) ,(tail (third f)) ,(tail (fourth f))))
                 ((and (consp f) (eq (car f) 'cond) (not (macrolet-shadowed-p 'cond)))
                  (let ((clauses (cdr f)))
                    (if (null clauses)
                        (tail nil)
                        (let ((c (car clauses)))
                          (unless (and (consp c) (consp (cdr c))) (fail))
                          (if (eq (car c) t)
                              (tail `(progn ,@(cdr c)))
                              `(if ,(car c)
                                   ,(tail `(progn ,@(cdr c)))
                                   ,(tail `(cond ,@(cdr clauses)))))))))
                 (t `(multiple-value-setq ,vars ,f)))))
      (let ((r (tail form)))
        (if found r :fail)))))

(defun %mv-setq-sink-inline (vars form)
  "(MULTIPLE-VALUE-SETQ VARS FORM) with FORM a call substituted inline whose
   tails are VALUES forms, as the expansion with the assignment at each tail
   (%MV-SETQ-SINK): the values go straight to the variables instead of
   through the multiple-value record, each boxed. NIL when it does not apply."
  (when (and (consp vars)
             (every (lambda (v) (and v (symbolp v) (not (keywordp v))
                                     (not (nth-value 1 (lookup-symbol-macro v)))))
                    vars)
             (= (length vars) (length (remove-duplicates vars)))
             (consp form) (symbolp (car form)) (car form)
             (not (macrolet-shadowed-p (car form))))
    ;; Whether the call is substituted depends on the scope, so the expansion
    ;; may not be reused elsewhere either way.
    (setf *expansion-unreusable* t)
    (let ((exp (if (local-function-entry (car form))
                   (maybe-expand-local-inline (car form) form)
                   (maybe-expand-inline (car form) form))))
      (when exp
        (let ((r (%mv-setq-sink vars exp)))
          (unless (eq r :fail) r))))))

(setf (gethash 'multiple-value-setq *macros*)
      (lambda (form)
        (unless (and (listp (cadr form)) (null (cdr (last (cadr form)))))
          (error 'program-error :format-control "MULTIPLE-VALUE-SETQ: ~S is not a list of variables"
                                :format-arguments (list (cadr form))))
        ;; (multiple-value-setq (var1 var2 ...) values-form)
        ;; Correct expansion: evaluate ALL place subforms FIRST (before values-form),
        ;; then evaluate values-form, then store. This matches (setf (values ...) form).
        (let* ((vars (cadr form))
               (values-form (caddr form))
               (split (let ((sp (or (%mv-setq-split-floor vars values-form)
                                    (%mv-setq-sink-inline vars values-form))))
                        ;; Chosen from the local functions in scope here: see MULTIPLE-VALUE-BIND.
                        (when sp (setf *expansion-unreusable* t))
                        sp))
               (let-bindings '())   ; place temp bindings (evaluated before values-form)
               (store-vars '())     ; store variables for multiple-value-bind
               (setters '()))       ; setters (in order)
          ;; Process each variable left-to-right
          (dolist (v vars)
            (let ((sm-exp (lookup-symbol-macro v)))
              (if sm-exp
                  ;; Symbol macro: use get-setf-expansion to properly order side effects
                  (let* ((exp (multiple-value-list (%get-setf-expansion sm-exp)))
                         (temps (first exp))
                         (vals (second exp))
                         (stores (third exp))
                         (setter (fourth exp)))
                    ;; Collect place temp bindings (evaluated before values-form)
                    (dolist (pair (mapcar #'list temps vals))
                      (push pair let-bindings))
                    ;; Collect store vars and setter
                    (dolist (s stores) (push s store-vars))
                    (push setter setters))
                  ;; Regular variable: bind a store gensym and setq
                  (let ((sv (gensym "MVS")))
                    (push sv store-vars)
                    (push `(setq ,v ,sv) setters)))))
          ;; Build expansion with correct evaluation order:
          ;; 1. Place temps evaluated first
          ;; 2. Values-form evaluated second
          ;; 3. Setters run
          (let ((final-let-bindings (nreverse let-bindings))
                (final-store-vars (nreverse store-vars))
                (final-setters (nreverse setters)))
            (cond
              (split split)
              ((null vars)
                (let ((rv (gensym "MVSQ")))
                  `(multiple-value-bind (,rv) ,values-form ,rv)))
              (t
                `(let* ,final-let-bindings
                   (multiple-value-bind ,final-store-vars ,values-form
                     ,@final-setters
                     ,(car final-store-vars)))))))))

;;; --- nth-value ---

(setf (gethash 'nth-value *macros*)
      (lambda (form)
        `(nth ,(cadr form) (multiple-value-list ,(caddr form)))))

;;; --- psetq ---
;;; Parallel setq: evaluates all values first, then assigns.
;;; (psetq a e1 b e2) -> (let ((#:ta e1) (#:tb e2)) (setq a #:ta b #:tb) nil)

(setf (gethash 'psetq *macros*)
      (lambda (form)
        (%check-even-args form)
        (let* ((pairs (cdr form)))
          (if (null pairs)
              'nil
              (let* ((vars (loop for v in pairs by #'cddr collect v))
                     (vals (loop for v in (cdr pairs) by #'cddr collect v)))
                ;; Per CL spec: if any var is a symbol-macro, treat as PSETF
                ;; with each var replaced by its symbol-macro expansion.
                (let ((expanded-vars
                       ;; Asked through LOOKUP-SYMBOL-MACRO, which ties this expansion to the scope.
                       (mapcar (lambda (v)
                                 (multiple-value-bind (exp found) (lookup-symbol-macro v)
                                   (if found exp v)))
                               vars)))
                  (if (some (lambda (v ev) (not (eq v ev))) vars expanded-vars)
                      ;; Has symbol-macros: delegate to psetf with expanded places
                      `(psetf ,@(loop for ev in expanded-vars for val in vals
                                      append (list ev val)))
                      ;; Normal psetq: capture values then assign
                      (let ((tmps (mapcar (lambda (v) (declare (ignore v)) (gensym "PSETQ")) vars)))
                        `(let (,@(mapcar #'list tmps vals))
                           (setq ,@(loop for var in vars for tmp in tmps
                                         append (list var tmp)))
                           nil)))))))))

;;; --- with-hash-table-iterator ---
;;; (with-hash-table-iterator (name hash-table) body...)
;;; Defines a local function NAME that iterates over the hash table.
;;; Each call returns: (values more? key value)
(setf (gethash 'with-hash-table-iterator *macros*)
      (lambda (form)
        (%check-with-iterator-form form)
        (let ((name (caadr form))
              (ht-expr (cadadr form))
              (body (cddr form)))
          (let ((vec-var (gensym "HTVEC"))
                (idx-var (gensym "HTIDX"))
                (end-var (gensym "HTEND"))
                (k-var (gensym "HTK"))
                (v-var (gensym "HTV")))
            ;; The entries are copied out first (key, value, key, value, ...), so the body
            ;; may change the table while it iterates.
            `(let* ((,vec-var (hash-table-flat ,ht-expr))
                    (,idx-var 0)
                    (,end-var (length ,vec-var)))
               (declare (type fixnum ,idx-var ,end-var))
               ;; NAME is a macro (CLHS), so a call is the step itself in place: a call of a
               ;; local function would return the three values through the values channel, and
               ;; MULTIPLE-VALUE-BIND can bind them from the branches of this IF with no values at all.
               (macrolet ((,name ()
                            '(if (< ,idx-var ,end-var)
                                 (let ((,k-var (svref ,vec-var ,idx-var))
                                       (,v-var (svref ,vec-var (the fixnum (1+ ,idx-var)))))
                                   (setq ,idx-var (the fixnum (+ ,idx-var 2)))
                                   (values t ,k-var ,v-var))
                                 nil)))
                 ,@body))))))

;;; (%loop-hash-walk (WALK) ht) body...: binds WALK to the walk MAPHASH takes (Runtime.HashWalkBegin: a pooled
;;; snapshot of the entries, no copy made) around BODY and releases it in a cleanup. LOOP's hash-key / hash-value
;;; paths step it with %HASH-WALK-NEXT.
(setf (gethash (quote %loop-hash-walk) *macros*)
      (lambda (form)
        (destructuring-bind ((walk-var) ht-expr &rest body) (cdr form)
          `(let ((,walk-var (%hash-walk-begin ,ht-expr)))
             (unwind-protect (progn ,@body)
               (%hash-walk-end ,walk-var))))))

;;; --- psetf ---
;;; Parallel setf: evaluates all new values first, then does all assignments.
;;; (psetf p1 v1 p2 v2 ...) -> (let ((#:t1 v1) (#:t2 v2) ...) (setf p1 #:t1) (setf p2 #:t2) ... nil)
(setf (gethash 'psetf *macros*)
      (lambda (form)
        ;; (psetf p1 v1 p2 v2 ...): evaluates left-to-right (p1 subforms, v1, p2 subforms, v2, ...),
        ;; then does all assignments in parallel.
        (%check-even-args form)
        (let* ((pairs (cdr form)))
          (if (null pairs)
              'nil
              (let* ((places (loop for p in pairs by #'cddr collect p))
                     (vals   (loop for p in (cdr pairs) by #'cddr collect p))
                     (expansions
                      (mapcar (lambda (p)
                                (multiple-value-list (%get-setf-expansion p)))
                              places))
                     ;; Per-pair value temps: ONE temp per STORE variable of that
                     ;; place (a (values a b c) place has 3 stores -> capture 3 values
                     ;; of the value form). A single temp dropped the secondaries, so
                     ;; (psetf (values a b c) (values 1 2 3) ...) only set a (ANSI
                     ;; PSETF.41).
                     (val-tmp-lists
                      (mapcar (lambda (exp)
                                (mapcar (lambda (s) (declare (ignore s)) (gensym "PSETF-V"))
                                        (third exp)))
                              expansions))
                     ;; Interleave: (place1-subform-bindings value1-capture
                     ;;              place2-subform-bindings value2-capture ...)
                     ;; Each value-capture binds the pair's value-temps to the value
                     ;; form's values via multiple-value-bind (left-to-right order).
                     (interleaved
                      (apply #'append
                             (mapcar (lambda (exp val val-tmps)
                                       (append
                                        (mapcar #'list (first exp) (second exp))
                                        (list (list :mvb val-tmps val))))
                                     expansions vals val-tmp-lists)))
                     (assignments
                      (mapcar (lambda (exp val-tmps)
                                (let ((stores (third exp))
                                      (setter (fourth exp)))
                                  `(let ,(mapcar #'list stores val-tmps)
                                     ,setter)))
                              expansions val-tmp-lists)))
                ;; Build the let*-like body: subform temps via plain bindings, value
                ;; captures via nested multiple-value-bind (can't sit in a let* binding
                ;; list). Fold from the inside out.
                (labels ((emit (binds)
                           (if (null binds)
                               `(progn ,@assignments nil)
                               (let ((b (car binds)))
                                 (if (and (consp b) (eq (car b) :mvb))
                                     `(multiple-value-bind ,(second b) ,(third b)
                                        ,(emit (cdr binds)))
                                     `(let (,b) ,(emit (cdr binds))))))))
                  (emit interleaved)))))))

;;; --- prog / prog* ---
;;; (prog (var-bindings) tag/form...) == (block nil (let (var-bindings) (tagbody tag/form...)))
;;; (prog* (var-bindings) tag/form...) == (block nil (let* (var-bindings) (tagbody tag/form...)))
(setf (gethash 'prog *macros*)
      (lambda (form)
        (%check-prog-bindings form)
        (let ((bindings (cadr form))
              (body     (cddr form)))
          ;; Lift leading declares from body into the let's body so extract-specials can see them
          (let ((decls nil) (remaining body))
            (loop while (and remaining (consp (car remaining)) (eq (caar remaining) 'declare))
                  do (push (pop remaining) decls))
            `(block nil
               (let ,bindings
                 ,@(nreverse decls)
                 (tagbody ,@remaining)))))))

(setf (gethash 'prog* *macros*)
      (lambda (form)
        (%check-prog-bindings form)
        (let ((bindings (cadr form))
              (body     (cddr form)))
          ;; Lift leading declares from body into the let*'s body
          (let ((decls nil) (remaining body))
            (loop while (and remaining (consp (car remaining)) (eq (caar remaining) 'declare))
                  do (push (pop remaining) decls))
            `(block nil
               (let* ,bindings
                 ,@(nreverse decls)
                 (tagbody ,@remaining)))))))

;;; --- progv ---
;;; Dynamically bind symbols to values for duration of body.
;;; Uses DynamicBindings.ProgvBind/ProgvUnbind for true dynamic binding.
(setf (gethash 'progv *macros*)
      (lambda (form)
        (let ((syms-expr (cadr form))
              (vals-expr (caddr form))
              (body (cdddr form)))
          (let ((depth-var (gensym "PDEPTH")))
            ;; %PROGV-BIND answers the depth of the binding stack before the bindings, which %PROGV-UNBIND returns to.
            `(let ((,depth-var (%progv-bind ,syms-expr ,vals-expr)))
               (unwind-protect
                 (progn ,@body)
                 (%progv-unbind ,depth-var)))))))

;;; MULTIPLE-VALUE-CALL: evaluate fn-form, collect all values from each arg-form,
;;; and apply fn to the combined list of values.
;;; Expands to: (apply fn (append (multiple-value-list a1) (multiple-value-list a2) ...))
;;; multiple-value-call is a special operator (CLHS 3.1.2.1.2.1): handled in cil-compiler.lisp

;;; --- pprint-logical-block ---
;;; (pprint-logical-block (stream-sym list &key prefix per-line-prefix suffix) &body body)
;;; Implements pprint-pop and pprint-exit-if-list-exhausted as local macros.
(setf (gethash 'pprint-logical-block *macros*)
      (lambda (form)
        (let* ((header (cadr form))
               (body (cddr form))
               (stream-sym (car header))
               (list-form (cadr header))
               ;; Parse keyword args from header (3rd element onward)
               (rest-header (cddr header))
               (prefix nil)
               (per-line-prefix nil)
               (suffix nil))
          ;; Extract :prefix/:per-line-prefix/:suffix from rest-header
          (do ((r rest-header (cddr r)))
              ((null r))
            ;; A keyword given twice: the leftmost value is the one (CLHS 3.4.1.4).
            (cond ((eq (car r) :prefix) (unless prefix (setf prefix (cadr r))))
                  ((eq (car r) :per-line-prefix) (unless per-line-prefix (setf per-line-prefix (cadr r))))
                  ((eq (car r) :suffix) (unless suffix (setf suffix (cadr r))))))
          ;; The keywords of the header are :PREFIX, :PER-LINE-PREFIX and :SUFFIX, each with a value, and it is an error to
          ;; give both :PREFIX and :PER-LINE-PREFIX (CLHS): a program error at macroexpansion, as in SBCL.
          (let ((allow-other (do ((r rest-header (cddr r))) ((null r) nil)
                               (when (and (eq (car r) :allow-other-keys) (cadr r)) (return t)))))
            (unless (listp rest-header)
              (error 'program-error :format-control "PPRINT-LOGICAL-BLOCK: malformed keyword list ~S" :format-arguments (list rest-header)))
            (when (oddp (length rest-header))
              (error 'program-error :format-control "PPRINT-LOGICAL-BLOCK: odd number of keyword arguments in ~S" :format-arguments (list rest-header)))
            (do ((r rest-header (cddr r)))
                ((null r))
              (unless (or allow-other (member (car r) '(:prefix :per-line-prefix :suffix :allow-other-keys)))
                (error 'program-error :format-control "PPRINT-LOGICAL-BLOCK: unknown keyword ~S (allowed: :PREFIX :PER-LINE-PREFIX :SUFFIX)"
                                      :format-arguments (list (car r)))))
            (when (and (do ((r rest-header (cddr r))) ((null r) nil) (when (eq (car r) :prefix) (return t)))
                       (do ((r rest-header (cddr r))) ((null r) nil) (when (eq (car r) :per-line-prefix) (return t))))
              (error 'program-error :format-control "PPRINT-LOGICAL-BLOCK: :PREFIX and :PER-LINE-PREFIX cannot both be given")))
          ;; CLHS PPRINT-LOGICAL-BLOCK: the stream designator NIL means
          ;; *STANDARD-OUTPUT* and T means *TERMINAL-IO*. Both are constants and
          ;; neither may be bound, so a designator gets a gensym bound to the
          ;; stream it names; only a real variable name is bound to itself.
          ;; T used to fall through and emit (let ((t ...)) ...).
          (let* ((designator (or (null stream-sym) (eq stream-sym t)))
                 (actual-stream (if designator
                                    (gensym "PPRINT-STREAM")
                                    stream-sym))
                 (list-var (gensym "PPRINT-LIST"))
                 (count-var (gensym "PPRINT-COUNT"))
                 ;; PPRINT-POP and PPRINT-EXIT-IF-LIST-EXHAUSTED leave this block, not
                 ;; whatever NIL block (a LOOP, say) the call sits in.
                 (block-var (gensym "PPRINT-BLOCK"))
                 (pfx-var (gensym "PPRINT-PREFIX"))
                 (real-var (gensym "PPRINT-REAL")))
            `(let* ((,real-var ,(cond ((null stream-sym) '*standard-output*)
                                      ((eq stream-sym t) '*terminal-io*)
                                      (t actual-stream)))
                    (,actual-stream (%pprint-shadow-for ,real-var)))
               (declare (ignorable ,actual-stream))
              (unwind-protect
               (let (,@(cond ((null stream-sym) `((*standard-output* ,actual-stream)))
                             ((eq stream-sym t) `((*terminal-io* ,actual-stream))))
                     (,list-var ,list-form)
                     (,count-var 0)
                     (.first-pop. t)
                     (,pfx-var nil)
                     (.pplb-normal. nil))
                 (declare (ignorable ,count-var .first-pop. ,pfx-var .pplb-normal.))
                 ;; The prefix expression is evaluated once. CLHS: it must be a string
                 ;; (NIL is a type error here, which ansi-test checks; SBCL accepts NIL).
                 ,@(when (or prefix per-line-prefix)
                     `((setq ,pfx-var ,(or prefix per-line-prefix))
                       (unless (stringp ,pfx-var)
                         (error 'type-error :datum ,pfx-var :expected-type 'string))))
                 ,@(when suffix
                     `((let ((.sfx. ,suffix))
                         (unless (stringp .sfx.)
                           (error 'type-error :datum .sfx. :expected-type 'string)))))
                 ;; *print-circle* support: scan list and check for circle labels
                 (let ((.circle-started. (%pprint-circle-scan ,list-var)))
                   (unwind-protect
                     (let ((.circle-label. (%pprint-circle-check-root ,list-var)))
                       (cond
                         ;; Back-reference (#n#): print label and skip entire block
                         ((and (stringp .circle-label.)
                               (> (length .circle-label.) 0)
                               (char= (char .circle-label. (1- (length .circle-label.))) #\#))
                          (write-string .circle-label. ,actual-stream))
                         ;; Normal or forward-reference: print label prefix if any, then block
                         (t
                          (when (stringp .circle-label.)
                            (write-string .circle-label. ,actual-stream))
                          (if (not (listp ,list-var))
                              (write ,list-var :stream ,actual-stream)
                              ;; Check *print-level*
                              (let ((.plevel. (if (boundp '*%pprint-level*) *%pprint-level* 0)))
                                (if (and *print-level* (>= .plevel. *print-level*))
                                    (write-string "#" ,actual-stream)
                                    (let ((*%pprint-level* (1+ .plevel.)))
                                      (declare (special *%pprint-level*))
                                      ;; CLHS: logical-block prefix/suffix print regardless of
                                      ;; *print-pretty*: only the dynamic newline/indent
                                      ;; (%pprint-start/end-block) is gated on pretty.
                                      ,@(when (or prefix per-line-prefix)
                                          `((write-string ,pfx-var ,actual-stream)))
                                      (%pprint-start-block ,actual-stream
                                        ,(if (or prefix per-line-prefix) `(length ,pfx-var) 0)
                                        ,@(when per-line-prefix (list pfx-var)))
                                      (unwind-protect
                                        (prog1 (block ,block-var
                                          (macrolet ((pprint-exit-if-list-exhausted ()
                                                       (list 'when (list 'null ',list-var) (list 'return-from ',block-var)))
                                                     (pprint-pop ()
                                                       (list 'progn
                                                             ;; *print-length*: write "..." at the length boundary
                                                             ;; when a proper list (cons) or an exhausted list
                                                             ;; (nil) remains. A non-nil DOTTED tail (improper,
                                                             ;; non-cons cdr) is not a length-limited element: it
                                                             ;; must still print as ". <atom>" even at the boundary
                                                             ;; (ANSI PPRINT-POP.6). nil still yields "..." so an
                                                             ;; empty list at length 0 truncates (PPRINT-POP.1/9).
                                                             (list 'when (list 'and '*print-length*
                                                                           (list '>= ',count-var '*print-length*)
                                                                           (list 'listp ',list-var))
                                                                   (list 'write-string "..." ',actual-stream)
                                                                   (list 'return-from ',block-var))
                                                             (list 'setf ',count-var (list '+ ',count-var 1))
                                                             ;; Circle check: back-ref (#n#) or forward-ref (#n=) -> print ". #n#" or ". #n=CONTENT"
                                                             (list 'let (list (list '.cdr-circle. (list '%pprint-circle-check ',list-var)))
                                                               (list 'when (list 'and (list 'not '.first-pop.)
                                                                                      (list 'stringp '.cdr-circle.)
                                                                                      (list '> (list 'length '.cdr-circle.) 0))
                                                                     (list 'write-string ". " ',actual-stream)
                                                                     (list 'write-string '.cdr-circle. ',actual-stream)
                                                                     ;; forward-ref: also write the cons content after the "#n=" prefix
                                                                     (list 'when (list 'char= (list 'char '.cdr-circle. (list '1- (list 'length '.cdr-circle.))) '#\=)
                                                                           (list '%pprint-write-content ',actual-stream ',list-var))
                                                                     (list 'setf ',list-var nil)
                                                                     (list 'return-from ',block-var)))
                                                             (list 'cond
                                                                   (list (list 'null ',list-var) nil)
                                                                   (list (list 'not (list 'consp ',list-var))
                                                                         (list 'write-string ". " ',actual-stream)
                                                                         (list 'write ',list-var :stream ',actual-stream)
                                                                         (list 'setf ',list-var nil)
                                                                         (list 'return-from ',block-var))
                                                                   (list t (list 'prog1 (list 'car ',list-var)
                                                                                 (list 'setf ',list-var (list 'cdr ',list-var))
                                                                                 (list 'setf '.first-pop. nil)))))))
                                            ,@body))
  (setq .pplb-normal. t))
                                        ,@(when suffix
                                            `((%pprint-set-block-suffix ,suffix)))
                                        (if .pplb-normal.
                                            (%pprint-end-block)
                                            (%pprint-end-block-abandoned ,actual-stream)))
                                      ,@(when suffix
                                          `((write-string ,suffix ,actual-stream))))))))))
                     (when .circle-started. (%pprint-circle-end))))
                 nil)
               (%pprint-shadow-finish ,real-var ,actual-stream)))))))

;;; --- print-unreadable-object ---
;;; (print-unreadable-object (object stream &key type identity) &body body)
(setf (gethash 'print-unreadable-object *macros*)
      (lambda (form)
        (let* ((header (cadr form))
               (body (cddr form))
               (object-form (car header))
               (stream-form (cadr header))
               ;; Parse keyword args from header (3rd element onward)
               (rest-header (cddr header))
               (type-flag nil)
               (identity-flag nil)
               (obj-var (gensym "OBJ"))
               (stream-var (gensym "STREAM")))
          ;; Extract :type and :identity from rest-header
          (do ((r rest-header (cddr r)))
              ((null r))
            (cond ((eq (car r) :type) (setf type-flag (cadr r)))
                  ((eq (car r) :identity) (setf identity-flag (cadr r)))))
          (let ((type-printed-var (gensym "TYPE-PRINTED")))
            `(let ((,obj-var ,object-form)
                   (,stream-var (let ((.s. ,stream-form))
                                  (cond ((eq .s. t) *terminal-io*)
                                        ((null .s.) *standard-output*)
                                        (t .s.)))))
               (when *print-readably*
                 (error 'print-not-readable :object ,obj-var))
               (write-string "#<" ,stream-var)
               (let ((,type-printed-var (when ,type-flag
                                          ;; The type name prints the way PRIN1/PRINC
                                          ;; would under the current *PRINT-ESCAPE*
                                          ;; (package prefix, |escapes|), as SBCL does.
                                          (let ((.ty. (type-of ,obj-var)))
                                            (if (symbolp .ty.)
                                                (write .ty. :stream ,stream-var)
                                                (write .ty. :stream ,stream-var
                                                       :circle nil :level nil :length nil)))
                                          t)))
                 ;; Always write a space after type (gives "#<TYPE >" when no body/identity)
                 (when ,type-printed-var (write-char #\Space ,stream-var))
                 ,@body
                 (when ,identity-flag
                   ;; With no body forms the type's space is the only one before identity.
                   (unless (and ,(null body) ,type-printed-var)
                     (write-char #\Space ,stream-var))
                   (format ,stream-var "~D" (%object-id ,obj-var))))
               (write-char #\> ,stream-var)
               nil)))))

;;; MULTIPLE-VALUE-PROG1: evaluate first-form, save all its values,
;;; evaluate remaining forms for side effects, then return saved values.
;;; multiple-value-prog1 is a special operator (CLHS 3.1.2.1.2.1): handled in cil-compiler.lisp

;;; TIME: evaluate form, print elapsed time and GC statistics, return values
;;; Note: dotcl:gc-stats is referenced via FIND-SYMBOL so the source can be
;;; read by host SBCL during cross-compile (where package DOTCL does not exist).
;; (step form): CLHS allows an implementation to evaluate FORM without any interactive
;; stepping; dotcl has no stepper, so it evaluates FORM and returns its values.
(setf (gethash 'step *macros*)
      (lambda (form)
        (unless (and (consp (cdr form)) (null (cddr form)))
          (error 'program-error :format-control "STEP: wrong number of arguments: ~D (expected 1)"
                                :format-arguments (list (length (cdr form)))))
        (cadr form)))

(setf (gethash 'time *macros*)
      (lambda (form)
        (let ((start-var  (gensym "TIME-START"))
              (stats0-var (gensym "TIME-STATS0"))
              (result-var (gensym "TIME-RESULT"))
              (end-var    (gensym "TIME-END"))
              (stats1-var (gensym "TIME-STATS1"))
              (gc-stats   (or (find-symbol "GC-STATS" "DOTCL")
                              (intern "GC-STATS" "DOTCL")))
              (body (cadr form)))
          `(let ((,stats0-var (,gc-stats))
                 (,start-var  (get-internal-real-time)))
             (let ((,result-var (multiple-value-list ,body)))
               (let ((,end-var    (get-internal-real-time))
                     (,stats1-var (,gc-stats)))
                 (format *trace-output*
                         "~&Evaluation took:~%  ~,3F seconds of real time~%  GC: gen0 +~D, gen1 +~D, gen2 +~D~%  ~:D bytes allocated~%"
                         (/ (- ,end-var ,start-var) (float internal-time-units-per-second))
                         (- (nth 0 ,stats1-var) (nth 0 ,stats0-var))
                         (- (nth 1 ,stats1-var) (nth 1 ,stats0-var))
                         (- (nth 2 ,stats1-var) (nth 2 ,stats0-var))
                         (- (nth 4 ,stats1-var) (nth 4 ,stats0-var)))
                 (values-list ,result-var)))))))

;;; TRACE: (trace fn1 fn2 ...) -> (%trace 'fn1 'fn2 ...)
(setf (gethash 'trace *macros*)
      (lambda (form)
        `(%trace ,@(mapcar (lambda (n) `',n) (cdr form)))))

;;; UNTRACE: (untrace fn1 fn2 ...) -> (%untrace 'fn1 'fn2 ...)
(setf (gethash 'untrace *macros*)
      (lambda (form)
        `(%untrace ,@(mapcar (lambda (n) `',n) (cdr form)))))


;;; --- dotcl-cltl2 macros --------------------------------------------
;;; The dotcl-cltl2 PACKAGE and its functions live in cil-stdlib.lisp (compiled as
;;; user code so they are runtime-callable). Only the macros belong in *macros*.
;;; Ensure the package exists for the macro-key symbol (host SBCL during cross-
;;; compile has no dotcl-cltl2 yet; at dotcl runtime cil-stdlib created it first).
(let ((pkg (or (find-package "DOTCL-CLTL2")
               (make-package "DOTCL-CLTL2" :use '("CL")))))
  ;; define-declaration: make it a MACRO so the declaration NAME is not evaluated
  ;; as a variable (the trivia "Unbound variable: OPTIMIZER" cause). dotcl ignores
  ;; unknown declarations, so expanding to the quoted name is sufficient.
  (setf (gethash (intern "DEFINE-DECLARATION" pkg) *macros*)
        (lambda (form) (list 'quote (cadr form))))
  ;; compiler-let (CLtL1 5.3.2): the bindings are in effect while the BODY is
  ;; EXPANDED, and not at run time. It exists so that a macro in the body can
  ;; read a variable the surrounding code set -- series does exactly this, with
  ;; five (compiler-let ((*optimize-series-expressions* nil)) ...) forms whose
  ;; value its EOPTIF macro reads while expanding.
  ;;
  ;; Expanding to LET was the opposite of the semantics on both ends: the macro
  ;; in the body expanded before the binding existed (so it read the global),
  ;; and the binding was then live at run time (so a FUNCTION called in the body
  ;; saw it). Checked against sb-cltl2:compiler-let, which answers
  ;; (:inner :outer) for a body that reads the variable both ways.
  ;;
  ;; The body has to be walked HERE, while the bindings are up: the compiler
  ;; expands lazily as it descends, which would happen after this returns and
  ;; the bindings were gone. So bind with PROGV, MACROEXPAND-ALL the body, and
  ;; hand back the expansion -- which carries no binding of its own.
  (setf (gethash (intern "COMPILER-LET" pkg) *macros*)
        (lambda (form)
          (let ((vars '()) (vals '()))
            ;; (var value) or a bare var, which binds NIL -- as in SBCL. The
            ;; value form is evaluated now, in the expanding image.
            (dolist (b (cadr form))
              (cond ((consp b) (push (car b) vars) (push (eval (cadr b)) vals))
                    (t (push b vars) (push nil vals))))
            (setq vars (nreverse vars) vals (nreverse vals))
            (let ((body (cons 'progn (cddr form)))
                  ;; The code walker is a runtime function (cil-stdlib), reached
                  ;; by name because the compiler's own package does not have
                  ;; it.
                  (mea (dolist (spec '(("MACROEXPAND-ALL" . "DOTCL-CLTL2")
                                       ("%MACROEXPAND-ALL" . "DOTCL")))
                         (let* ((pkg (find-package (cdr spec)))
                                (s (and pkg (find-symbol (car spec) pkg))))
                           (when (and s (fboundp s)) (return s))))))
              (if mea
                  (progv vars vals (funcall mea body))
                  ;; No walker in this image. Binding around a body nobody
                  ;; expands yet buys nothing, but returning the body unbound is
                  ;; still closer than a runtime LET: nothing sees a binding
                  ;; that CLtL1 does not put there.
                  body))))))

(defun %mv-split-macro (vars value-form body)
  "(MULTIPLE-VALUE-BIND VARS (M ARGS...) BODY...) with M a user macro that expands, at this place, into
   a VALUES form (opticl's PIXEL of an image whose type is declared: (VALUES (AREF I Y X 0) ...)):
   the bindings of that VALUES by %MV-SPLIT-VALUES, so the values are not captured and read back."
  (when (and (consp value-form) (symbolp (car value-form)) (car value-form)
             (consp vars)
             (not *cross-compiling*)
             (not (member (car value-form) '(values multiple-value-bind)))
             (not (special-operator-p (car value-form)))
             ;; A MACROLET macro counts too (WITH-HASH-TABLE-ITERATOR's NAME is one); a local
             ;; function of the name does not.
             (or (not (%op-shadowed-p (car value-form)))
                 (and (not (local-function-entry (car value-form)))
                      *lexical-operators* (%lexical-macro-expander (car value-form))))
             (not (eq (symbol-package (car value-form)) (find-package "COMMON-LISP"))))
    (let ((expander (find-macro-expander (car value-form))))
      (when expander
        (let ((e (ignore-errors (funcall expander value-form))))
          (cond ((and (consp e) (eq (car e) 'values))
                 (%mv-split-values vars e body))
                ;; An expansion that is a branching form with VALUES tails: the branches store the
                ;; values into temporaries (%MV-SPLIT-BRANCHES), none go through the values channel.
                ((and (consp e) *lexical-operators* (%lexical-macro-expander (car value-form)))
                 (%mv-split-branches vars e body))))))))

;;; DEFCLASS expands into DEFMETHOD forms for its readers, writers and accessors, and DEFINE-CONDITION into a DEFCLASS. A program
;;; that watches *MACROEXPAND-HOOK* (a documentation parser) would see those forms as definitions the user never wrote, so
;;; the expansions name these two macros instead: they expand exactly as DEFMETHOD and DEFCLASS do, but the hook sees only
;;; their own names.
(setf (gethash '%defmethod *macros*)
      (lambda (form) (funcall (gethash 'defmethod *macros*) (cons 'defmethod (cdr form)))))
(setf (gethash '%defclass *macros*)
      (lambda (form) (funcall (gethash 'defclass *macros*) (cons 'defclass (cdr form)))))
