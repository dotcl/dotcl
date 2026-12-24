;;; cil-stdlib.lisp: Standard library functions implemented in Lisp
;;; These are compiled alongside user code to provide higher-order
;;; sequence functions, set operations, and other utilities.
;;;
;;; NOTE: No (in-package ...) here: this file is compiled as user code,
;;; not loaded into the compiler's own package.

;;; ============================================================
;;; Built-in function wrappers (for #'eql, #'eq, etc.)
;;; ============================================================

;; These are compiled as real functions so that (function eql) works.
;; The body calls the built-in compiler primitive which emits Runtime.Eql etc.

(defun eq (a b) (eq a b))
(defun eql (a b) (eql a b))
(defun equal (a b) (equal a b))
(defun not (x) (not x))
(defun identity (x) x)
(defun car (x) (car x))
(defun cdr (x) (cdr x))
(defun cons (a b) (cons a b))
(defun atom (x) (atom x))
(defun null (x) (null x))
(defun numberp (x) (numberp x))
(defun integerp (x) (integerp x))
(defun symbolp (x) (symbolp x))
(defun stringp (x) (stringp x))
(defun characterp (x) (characterp x))
(defun functionp (x) (functionp x))
(defun consp (x) (consp x))
(defun listp (x) (listp x))
(defun zerop (x) (zerop x))
(defun plusp (x) (plusp x))
(defun minusp (x) (minusp x))
(defun evenp (x) (evenp x))
(defun oddp (x) (oddp x))
(defun typep (x type &optional env)
  ;; The environment parameter is currently ignored.
  ;; CLHS specifies that env is used for type expansion (deftype).
  ;; It will be implemented when deftype environment support is added.
  (declare (ignore env))
  (typep x type))
(defun subtypep (type1 type2 &optional env)
  (declare (ignore env))
  (multiple-value-bind (r known) (subtypep type1 type2) (values r known)))
(defun aref (array &rest indices)
  ;; #'aref via funcall/apply. Direct (aref a i j ...) is handled rank-aware by the
  ;; compiler; here the rank-0..3 cases route back to that fast path, and rank >=4
  ;; goes through row-major-aref + array-row-major-index (both arbitrary-rank C#
  ;; primitives), so any rank works.
  (cond
    ((null indices) (aref array))
    ((null (cdr indices)) (aref array (car indices)))
    ((null (cddr indices)) (aref array (car indices) (cadr indices)))
    ((null (cdddr indices)) (aref array (car indices) (cadr indices) (caddr indices)))
    (t (row-major-aref array (apply #'array-row-major-index array indices)))))
(defun length (x) (length x))
(defun keywordp (x) (keywordp x))
(defun char (s i) (char s i))
; CHAR= is variadic; registered in Startup.cs as N-arg
(defun maphash (fn ht) (maphash fn ht))
(defun symbol-name (x) (symbol-name x))
(defun symbol-package (x) (symbol-package x))
(defun find-package (x) (find-package x))
(defun package-name (x) (package-name x))
(defun package-nicknames (x) (package-nicknames x))
(defun package-use-list (x) (package-use-list x))
(defun package-used-by-list (x) (package-used-by-list x))
(defun package-shadowing-symbols (x) (package-shadowing-symbols x))
(defun list-all-packages () (list-all-packages))
(defun delete-package (x) (delete-package x))
(defun make-package (name &key nicknames use) (make-package name :nicknames nicknames :use use))
(defun rename-package (pkg new-name &optional new-nicknames) (rename-package pkg new-name new-nicknames))
(defun find-symbol (name &optional (pkg *package*))
  (multiple-value-bind (s status) (find-symbol name pkg) (values s status)))
(defun intern (name &optional (pkg nil pkg-p))
  ;; An omitted package is left to the runtime, which checks *PACKAGE*; an explicit
  ;; NIL names the package "NIL".
  (multiple-value-bind (s status) (if pkg-p (intern name pkg) (intern name)) (values s status)))
(defun unintern (sym &optional (pkg *package*)) (unintern sym pkg))
(defun export (symbols &optional (pkg *package*))
  (if (listp symbols)
      (dolist (s symbols t) (%package-export pkg s))
      (%package-export pkg symbols)))
(defun import (symbols &optional (pkg *package*))
  (if (listp symbols)
      (dolist (s symbols t) (%package-import pkg s))
      (%package-import pkg symbols)))
(defun shadow (names &optional (pkg *package*))
  (if (listp names)
      (dolist (n names t) (%package-shadow pkg n))
      (%package-shadow pkg names)))
(defun shadowing-import (symbols &optional (pkg *package*))
  (if (listp symbols)
      (dolist (s symbols t) (%shadowing-import s pkg))
      (%shadowing-import symbols pkg)))
(defun unexport (symbols &optional (pkg *package*))
  (if (listp symbols)
      (dolist (s symbols t) (%unexport s pkg))
      (%unexport symbols pkg)))
(defun use-package (pkg-to-use &optional (pkg *package*))
  (if (listp pkg-to-use)
      (dolist (p pkg-to-use t) (%package-use pkg p))
      (%package-use pkg pkg-to-use)))
(defun unuse-package (pkg-to-remove &optional (pkg *package*))
  (if (listp pkg-to-remove)
      (dolist (p pkg-to-remove t) (%unuse-package p pkg))
      (%unuse-package pkg-to-remove pkg)))
; reverse and string are implemented in C# (Runtime.Sequences.cs / Runtime.cs)
(defun apply (fn &rest args)
  (unless args
    (error 'program-error
           :format-control "APPLY: too few arguments (expected a function and an argument list)"
           :format-arguments nil))
  (if (cdr args)
      (apply fn (apply #'list* args))
      (apply fn (car args))))
(defun first (x) (car x))
(defun second (x) (cadr x))
(defun third (x) (caddr x))
(defun cdddr (x) (cdr (cdr (cdr x))))
(defun cadddr (x) (car (cdr (cdr (cdr x)))))
(defun fourth (x) (cadddr x))
(defun fifth (x) (car (cdr (cdr (cdr (cdr x))))))
(defun sixth (x) (car (cdr (cdr (cdr (cdr (cdr x)))))))
(defun seventh (x) (car (cdr (cdr (cdr (cdr (cdr (cdr x))))))))
(defun eighth (x) (car (cdr (cdr (cdr (cdr (cdr (cdr (cdr x)))))))))
(defun ninth (x) (car (cdr (cdr (cdr (cdr (cdr (cdr (cdr (cdr x))))))))))
(defun tenth (x) (car (cdr (cdr (cdr (cdr (cdr (cdr (cdr (cdr (cdr x)))))))))))
(defun rest (x) (cdr x))
(defun endp (x)
  (unless (listp x)
    (error 'type-error :datum x :expected-type 'list))
  (null x))

(defun %check-index (n fn)
  "Check n is a non-negative integer, signal type-error if not."
  (unless (and (integerp n) (>= n 0))
    (error 'type-error :datum n :expected-type '(integer 0 *))))

;; The tail of the keyword argument list PLIST that starts at KEY, or NIL.
;; Keys are looked for only in key positions: a keyword that is the VALUE of
;; another key, (:export :accessor), is not the :ACCESSOR key (MEMBER took it
;; for one).
(defun %db-key-tail (key plist)
  (do ((p plist (cddr p)))
      ((atom p) nil)
    (when (eq (car p) key) (return p))))

(defun %db-key-ok (tail allowed aok)
  "True when the keyword argument list TAIL is well formed and holds no key outside ALLOWED (unless other
   keys are allowed): what Runtime.DbKeyOk answers in compiled code."
  (let ((aok (or aok (%db-allow-other-keys tail))))
    (and (do ((a tail (cddr a)))
             ((null a) t)
           (unless (and (consp a) (consp (cdr a)) (or aok (symbolp (car a))))
             (return nil)))
         (or aok
             (do ((p tail (cddr p)))
                 ((atom p) t)
               (unless (or (eq (car p) :allow-other-keys) (member (car p) allowed))
                 (return nil)))))))

(defun %db-key-slow (tail allowed aok)
  "The checks of a destructuring &KEY that signal: the shape of the keyword argument list, then a key
   outside ALLOWED."
  (%check-key-list tail (or aok (%db-allow-other-keys tail)))
  (%check-key-arguments tail allowed aok)
  nil)

(defun %db-key-check (tail allowed aok)
  "Signal the PROGRAM-ERROR for a malformed keyword argument list or an unknown key, unless other keys
   are allowed. Compiled code asks Runtime.DbKeyOk first and calls %DB-KEY-SLOW only when that says no."
  (%db-key-slow tail allowed aok))

(defun %check-key-list (tail &optional allow-non-symbol)
  "Signal PROGRAM-ERROR unless TAIL is a well-formed keyword argument list.
   The part of an argument list that a destructuring lambda list's &KEY consumes
   must be a proper list of even length whose keys are symbols (CLHS 3.4.1.4.1,
   3.5.1.6). DESTRUCTURING-BIND used to look each key up with MEMBER and never
   check the shape, so a malformed list quietly bound every key to its default:
   with the pattern (&key pathname depends-on), the argument list

     (:pathname :depends-on (\"a\" \"b\"))

   -- what a component form reads as when a #+FEATURE datum before :DEPENDS-ON
   is absent -- bound PATHNAME to :DEPENDS-ON and DEPENDS-ON to NIL, and the
   mistake surfaced much later as a complaint about whatever the shifted value
   was then passed to. ALLOW-NON-SYMBOL skips the symbol check only (CLHS 3.5.1.5)."
  (do ((a tail (cddr a)))
      ((null a) tail)
    (unless (and (consp a) (consp (cdr a)))
      (error 'program-error
             :format-control "odd number of keyword arguments: ~s"
             :format-arguments (list tail)))
    (unless (or allow-non-symbol (symbolp (car a)))
      (error 'program-error
             :format-control "keyword argument name is not a symbol: ~s"
             :format-arguments (list (car a))))))

(defun %db-allow-other-keys (plist)
  "The value of the leftmost :ALLOW-OTHER-KEYS in the keyword argument list."
  (do ((p plist (cddr p)))
      ((atom p) nil)
    (when (eq (car p) :allow-other-keys)
      (return (cadr p)))))

(defun %check-key-arguments (tail allowed-keys allow-other-keys-p)
  "Reject a keyword argument not in ALLOWED-KEYS unless other keys are allowed."
  (unless (or allow-other-keys-p (%db-allow-other-keys tail))
    (do ((p tail (cddr p)))
        ((atom p) nil)
      (let ((key (car p)))
        (unless (or (eq key :allow-other-keys) (member key allowed-keys))
          (error 'program-error
                 :format-control "unknown keyword: ~s; expected one of ~s"
                 :format-arguments (list key allowed-keys)))))))

(defun %db-count-message (nreq max)
  (cond ((eql nreq max) (format nil "exactly ~D" nreq))
        ((null max) (format nil "at least ~D" nreq))
        (t (format nil "between ~D and ~D" nreq max))))

(defun %db-too-few (list nreq max)
  "Signal the PROGRAM-ERROR for a destructuring LIST that runs out before every
   required element of its lambda list is bound (CLHS 3.4.4, 3.4.5)."
  (error 'program-error
         :format-control "too few elements in ~s to satisfy the lambda list: ~a expected"
         :format-arguments (list list (%db-count-message nreq max))))

(defun %check-type-store (place value type type-string)
  "The failure arm of CHECK-TYPE: signal, and answer the value a STORE-VALUE
   restart supplies."
  (restart-case
      (error 'simple-type-error
             :datum value :expected-type type
             :format-control "The value of ~S is ~S, which is not ~:[of type ~S~;~:*~A~]."
             :format-arguments (list place value type-string type))
    (store-value (v)
      :report (lambda (s)
                (if type-string
                    (format s "Supply a new value of type ~A." type-string)
                    (format s "Supply a new value of type ~S." type)))
      :interactive (lambda () (list (eval (read))))
      v)))

(defun %db-too-many (list nreq max)
  "Signal the PROGRAM-ERROR for a destructuring LIST with elements left over
   once its lambda list, which has no &REST, &BODY or &KEY, is satisfied."
  (error 'program-error
         :format-control "too many elements in ~s to satisfy the lambda list: ~a expected"
         :format-arguments (list list (%db-count-message nreq max))))

(defun last (list &optional (n 1))
  (%check-index n "LAST")
  ;; A dotted list is fine here -- (last '(a b . c)) is (b . c) -- but a
  ;; non-list is not: the walk below simply hands the argument back, so
  ;; (last 7) answered 7 instead of reporting it (BUTLAST already checks).
  (unless (listp list)
    (error 'type-error :datum list :expected-type 'list))
  ;; Return the last n conses of list (two-pointer approach)
  (let ((lead list))
    (dotimes (i n)
      (unless (consp lead) (return-from last list))
      (setq lead (cdr lead)))
    (do ((lag list (cdr lag)))
        ((not (consp lead)) lag)
      (setq lead (cdr lead)))))

(defun %circular-list-p (list)
  "True when LIST (which may be dotted) is a circular list."
  (let ((slow list) (fast list))
    (loop
      (unless (and (consp fast) (consp (cdr fast))) (return nil))
      (setq slow (cdr slow) fast (cddr fast))
      (when (eq slow fast) (return t)))))

(defun butlast (list &optional (n 1))
  (unless (listp list)
    (error 'type-error :datum list :expected-type 'list))
  (when (%circular-list-p list)
    (error 'type-error :datum list :expected-type 'list))
  (%check-index n "BUTLAST")
  (if (zerop n)
      (let ((head nil) (tail nil))
        (do ((cur list (cdr cur)))
            ((not (consp cur))
             (if tail (progn (rplacd tail cur) head) cur))
          (let ((cell (cons (car cur) nil)))
            (if tail (rplacd tail cell) (setq head cell))
            (setq tail cell))))
      (let ((lead list))
        (dotimes (i n)
          (unless (consp lead) (return-from butlast nil))
          (setq lead (cdr lead)))
        (let ((result nil))
          (do ((lag list (cdr lag)))
              ((not (consp lead)) (nreverse result))
            (push (car lag) result)
            (setq lead (cdr lead)))))))

(defun nbutlast (list &optional (n 1))
  (unless (listp list)
    (error 'type-error :datum list :expected-type 'list))
  (when (%circular-list-p list)
    (error 'type-error :datum list :expected-type 'list))
  (%check-index n "NBUTLAST")
  (when (zerop n) (return-from nbutlast list))
  (let ((lead list))
    (dotimes (i n)
      (unless (consp lead) (return-from nbutlast nil))
      (setq lead (cdr lead)))
    (unless (consp lead) (return-from nbutlast nil))
    (do ((lag list (cdr lag)))
        ((not (consp (cdr lead)))
         (rplacd lag nil)
         list)
      (setq lead (cdr lead)))))

(defun list-length (list)
  ;; Signal type-error for non-list
  (unless (listp list)
    (error 'simple-type-error :datum list :expected-type 'list
           :format-control "LIST-LENGTH: not a list: ~S" :format-arguments (list list)))
  ;; Tortoise-and-hare: returns NIL for circular lists per CL spec
  ;; For dotted lists, CDR-on-atom naturally signals type-error
  (do ((n 0 (+ n 2))
       (fast list (cddr fast))
       (slow list (cdr slow)))
      (nil)
    (when (null fast) (return n))
    (unless (listp fast)
      (error 'simple-type-error :datum fast :expected-type 'list
             :format-control "LIST-LENGTH: not a proper list: the list ~S ends in ~S"
             :format-arguments (list list fast)))
    (unless (listp (cdr fast))
      (error 'simple-type-error :datum (cdr fast) :expected-type 'list
             :format-control "LIST-LENGTH: not a proper list: the list ~S ends in ~S"
             :format-arguments (list list (cdr fast))))
    (when (null (cdr fast)) (return (+ n 1)))
    (when (and (> n 0) (eq fast slow)) (return nil))))
(defun nconc (&rest lists)
  ;; The end of an argument is looked for only when another argument follows it:
  ;; (NCONC H R R) links R to itself, and finding the end of the last R would walk
  ;; the circle that was just made (SBCL answers that circular list; series builds
  ;; its templates that way).
  (let ((head nil) (tail nil) (atom-seen nil))
    (do ((rest lists (cdr rest)))
        ((null rest) head)
      (let ((l (car rest)))
        (when atom-seen (error 'type-error :datum atom-seen :expected-type 'list))
        (when l
          (if head (rplacd tail l) (setq head l))
          (if (consp l)
              (when (cdr rest) (setq tail (last l)))
              (setq atom-seen l)))))))
;;; The old recursive walks are faster on a small tree; a tree of more than
;;; 4000 conses goes to the loop forms, which do not nest one frame per element.
(defun %tree-small-p (tree)
  (>= (%tree-budget tree 4000) 0))

(defun %tree-budget (tree n)
  (declare (type fixnum n))
  (loop
    (if (consp tree)
        (progn
          (setq n (%tree-budget (car tree) (- n 1)))
          (when (< n 0) (return n))
          (setq tree (cdr tree)))
        (return n))))

(defun string (x) (string x))
(defun gethash (key ht &optional default) (gethash key ht default))
(defun intern (name &optional (pkg nil pkg-p))
  ;; An omitted package is left to the runtime, which checks *PACKAGE*; an explicit
  ;; NIL names the package "NIL".
  (multiple-value-bind (s status) (if pkg-p (intern name pkg) (intern name)) (values s status)))
(defun gensym (&optional (prefix "G")) (gensym prefix))

;; Arithmetic wrappers (body uses 2-arg inline ops, not self-recursive)
(defun 1+ (x) (+ x 1))
(defun 1- (x) (- x 1))

(defun + (&rest args)
  (let ((result 0))
    (dolist (x args result) (setq result (+ result x)))))
;; CLHS: (- number &rest more): zero arguments is a program-error. The unary case
;; is a sign flip, not "subtract from 0": (- 0.0) is -0.0, and compile-sub uses
;; Runtime.Negate for the same reason. The (- x) / (- result x) below lower to the
;; inline two-argument op, so this is not self-recursive.
(defun - (&rest args)
  (if (null args)
      (error 'program-error :format-control "-: wrong number of arguments: 0 (expected at least 1)")
      (if (null (cdr args))
          (- (car args))
          (let ((result (car args)))
            (dolist (x (cdr args) result) (setq result (- result x)))))))
(defun * (&rest args)
  (let ((result 1))
    (dolist (x args result) (setq result (* result x)))))
;; Comparison ops are variadic per CLHS (number &rest more-numbers). The body
;; uses the 2-arg inline op (compiled to a direct Runtime call, NOT a self-call),
;; so #'= etc. accept any arity and match (= 1 2 3) direct-call semantics. Direct
;; multi-arg calls are still inlined by the compiler; these defuns back funcall/apply.
(defun = (number &rest more)
  ;; (= x) checks that X is a number; the one-argument call is lowered inline, not a self-call.
  (when (null more) (= number))
  ;; Every argument is checked, also those after the point the answer is known.
  (dolist (x more) (= x x))
  (dolist (x more t) (unless (= number x) (return nil))))
(defun < (number &rest more)
  (when (null more) (< number))
  ;; Every argument is checked, also those after the point the answer is known.
  (dolist (x more) (< x 0))
  (let ((prev number))
    (dolist (x more t) (if (< prev x) (setq prev x) (return nil)))))
(defun > (number &rest more)
  (when (null more) (> number))
  ;; Every argument is checked, also those after the point the answer is known.
  (dolist (x more) (> x 0))
  (let ((prev number))
    (dolist (x more t) (if (> prev x) (setq prev x) (return nil)))))
(defun <= (number &rest more)
  (when (null more) (<= number))
  ;; Every argument is checked, also those after the point the answer is known.
  (dolist (x more) (<= x 0))
  (let ((prev number))
    (dolist (x more t) (if (<= prev x) (setq prev x) (return nil)))))
(defun >= (number &rest more)
  (when (null more) (>= number))
  ;; Every argument is checked, also those after the point the answer is known.
  (dolist (x more) (>= x 0))
  (let ((prev number))
    (dolist (x more t) (if (>= prev x) (setq prev x) (return nil)))))

;; Attach 2-arg direct delegates to the comparison wrapper function objects
;; just defined (#'< handed to SORT etc.: the funcall path). Compiled call
;; sites already inline via compile-nary-comparison; this covers the
;; function-object path with the same C# comparators the 2-arg wrapper
;; bodies compile to (identical T/NIL results and type errors).
(%attach-numeric-compare-fast-paths)
;; Same for the arithmetic wrappers: #'+ handed to REDUCE / MAPCAR built an
;; args array and a &rest list per call.
(%attach-arith-fast-paths)

;;; ============================================================
;;; Sequence functions (list-specialized)
;;; ============================================================

;;; find, find-if, find-if-not are implemented in C# (Runtime.Find/FindIf) for performance

;;; remove, remove-if, remove-if-not, delete, delete-if, delete-if-not are implemented in C# (Runtime.RemoveFull/RemoveIf)


;;; substitute, substitute-if, substitute-if-not, nsubstitute, nsubstitute-if, nsubstitute-if-not
;;; are implemented in C# (Runtime.SubstituteFull/SubstituteIf/NsubstituteFull/NsubstituteIf)

;;; count, count-if, count-if-not are implemented in C# (Runtime.Count/CountIf) for performance

;;; position, position-if, position-if-not are implemented in C# (Runtime.Position/PositionIf) for performance

;;; reduce is implemented in C# (Runtime.Reduce) for performance

;;; every, some, notevery, notany are implemented in C# (Runtime.Every/Some)

(defun %map-multi (tails)
  ;; Helper: collect one step of args from cursor list.
  ;; Returns the args list (reversed), or nil if any cursor is exhausted.
  ;; Advances cursors in place.
  (let ((args nil))
    (do ((cs tails (cdr cs)))
        ((null cs) args)
      (let ((tail (car cs)))
        (when (null tail) (return nil))
        (push (car tail) args)
        (rplaca cs (cdr tail))))))

(defun %maplist-multi (tails)
  ;; Like %map-multi but collects tails (not cars) as args.
  (let ((args nil))
    (do ((cs tails (cdr cs)))
        ((null cs) args)
      (let ((tail (car cs)))
        (when (null tail) (return nil))
        (push tail args)
        (rplaca cs (cdr tail))))))

(defun %check-function-designator (name what value)
  "VALUE is a function or a symbol: a bad :test, :key or function argument of NAME is a type-error that says so."
  (unless (or (functionp value) (symbolp value))
    (error 'simple-type-error :datum value :expected-type '(or function symbol)
           :format-control "~A: ~A is not a function designator: ~S"
           :format-arguments (list name what value)))
  value)

(defun %check-set-keys (name test test-not key)
  (when (and test test-not)
    (error "~A: both :TEST and :TEST-NOT were supplied" name))
  (%check-function-designator name ":test" test)
  (%check-function-designator name ":test-not" test-not)
  (%check-function-designator name ":key" key))

(defun mapc (function list &rest more-lists)
  (%check-function-designator "MAPC" "the function" function)
  (cond
    ((null more-lists)
     (dolist (x list list)
       (funcall function x)))
    ((null (cdr more-lists))
     (let ((a list) (b (car more-lists)))
       (loop
         (when (or (null a) (null b)) (return list))
         (funcall function (car a) (car b))
         (setq a (cdr a) b (cdr b)))))
    (t
     (let ((tails (cons list more-lists)))
       (do ((args (%map-multi tails) (%map-multi tails)))
           ((null args) list)
         (apply function (nreverse args)))))))

(defun mapcan (function list &rest more-lists)
  (%check-function-designator "MAPCAN" "the function" function)
  (when (and more-lists (null (cdr more-lists)))
    (return-from mapcan
      (let ((a list) (b (car more-lists)) (result nil))
        (loop
          (when (or (null a) (null b)) (return result))
          (setq result (nconc result (funcall function (car a) (car b))))
          (setq a (cdr a) b (cdr b))))))
  (if (null more-lists)
      ;; Single list: keep a pointer to the tail instead of NCONCing the whole
      ;; result again per element, and call FUNCTION directly instead of
      ;; building an argument list for APPLY. NCONC's own rules are kept: a NIL
      ;; piece contributes nothing, and a non-list piece is only allowed last.
      (let ((head nil) (tail nil))
        (dolist (x list head)
          (let ((piece (funcall function x)))
            (if piece
                (if head
                    (if tail
                        (let ((new-tail (if (consp piece)
                                            (if (cdr piece) (last piece) piece)
                                            nil)))
                          ;; The new tail is found before PIECE is linked in: a piece
                          ;; that is the list already collected would otherwise make
                          ;; the result circular under LAST.
                          (setf (cdr tail) piece)
                          (setq tail new-tail))
                        (error 'type-error :datum head :expected-type 'list))
                    (progn
                      (setq head piece)
                      (setq tail (if (consp piece)
                                     (if (cdr piece) (last piece) piece)
                                     nil))))))))
      (let ((tails (cons list more-lists))
            (result nil))
        (do ((args (%map-multi tails) (%map-multi tails)))
            ((null args) result)
          (setq result (nconc result (apply function (nreverse args))))))))

(defun maplist (function list &rest more-lists)
  (%check-function-designator "MAPLIST" "the function" function)
  (when (and more-lists (null (cdr more-lists)))
    (return-from maplist
      (let ((a list) (b (car more-lists)) (result nil))
        (loop
          (when (or (null a) (null b)) (return (nreverse result)))
          (push (funcall function a b) result)
          (setq a (cdr a) b (cdr b))))))
  (if (null more-lists)
      (let ((result nil))
        (do ((tail list (cdr tail)))
            ((null tail) (nreverse result))
          (push (funcall function tail) result)))
      (let ((tails (cons list more-lists))
            (result nil))
        (do ((args (%maplist-multi tails) (%maplist-multi tails)))
            ((null args) (nreverse result))
          (push (apply function (nreverse args)) result)))))

(defun mapl (function list &rest more-lists)
  (%check-function-designator "MAPL" "the function" function)
  (when (and more-lists (null (cdr more-lists)))
    (return-from mapl
      (let ((a list) (b (car more-lists)))
        (loop
          (when (or (null a) (null b)) (return list))
          (funcall function a b)
          (setq a (cdr a) b (cdr b))))))
  (if (null more-lists)
      (do ((tail list (cdr tail)))
          ((null tail) list)
        (funcall function tail))
      (let ((tails (cons list more-lists)))
        (do ((args (%maplist-multi tails) (%maplist-multi tails)))
            ((null args) list)
          (apply function (nreverse args))))))

(defun mapcon (function list &rest more-lists)
  (%check-function-designator "MAPCON" "the function" function)
  (when (and more-lists (null (cdr more-lists)))
    (return-from mapcon
      (let ((a list) (b (car more-lists)) (result nil))
        (loop
          (when (or (null a) (null b)) (return result))
          (setq result (nconc result (funcall function a b)))
          (setq a (cdr a) b (cdr b))))))
  (if (null more-lists)
      (let ((result nil))
        (do ((tail list (cdr tail)))
            ((null tail) result)
          (setq result (nconc result (funcall function tail)))))
      (let ((tails (cons list more-lists))
            (result nil))
        (do ((args (%maplist-multi tails) (%maplist-multi tails)))
            ((null args) result)
          (setq result (nconc result (apply function (nreverse args))))))))

;;; ============================================================
;;; Type predicates
;;; ============================================================

(defun realp (x) (and (numberp x) (not (complexp x))))

;;; ============================================================
;;; List operations: LDIFF, TAILP, COPY-ALIST, REVAPPEND, NRECONC
;;; ============================================================

(defun tailp (object list)
  ;; Returns T if object is EQL to any tail (sublist) of list, including NIL
  (unless (listp list)
    (error 'type-error :datum list :expected-type 'list))
  (do ((tail list (cdr tail)))
      ((atom tail) (eql tail object))
    (when (eq tail object) (return t))))

(defun ldiff (list object)
  ;; Returns a fresh list of the elements of list before object (using eql)
  ;; If object not found, return a copy of the whole list (incl. dotted tail)
  (unless (listp list)
    (error 'type-error :datum list :expected-type 'list))
  (do ((tail list (cdr tail))
       (result nil))
      ((atom tail)
       ;; Hit atom tail: include it if not eql to object
       (if (eql tail object)
           (nreverse result)
           (nconc (nreverse result) tail)))
    (when (eq tail object) (return (nreverse result)))
    (push (car tail) result)))

(defun revappend (list tail)
  (do ((rest list (cdr rest))
       (result tail))
      ((null rest) result)
    (setq result (cons (car rest) result))))

(defun nreconc (list tail)
  (do ((rest list)
       (result tail))
      ((null rest) result)
    (let ((next (cdr rest)))
      (rplacd rest result)
      (setq result rest)
      (setq rest next))))

;;; ============================================================
;;; Property list operations
;;; ============================================================

(defun %member-proper (item indicator-list)
  "Like member but signals type-error for dotted indicator-list."
  (do ((inds indicator-list (cdr inds)))
      ((null inds) nil)
    (unless (consp inds)
      (error 'type-error :datum inds :expected-type 'list))
    (when (eq item (car inds))
      (return inds))))

(defun get-properties (plist indicator-list)
  ;; Search plist for any indicator in indicator-list
  ;; Returns: indicator, value, tail (or NIL NIL NIL if not found)
  (do ((tail plist (cddr tail)))
      ((null tail) (values nil nil nil))
    ;; An element with no value after it is a malformed plist (CLHS 14.1.2.2): a type-error when
    ;; the walk gets to it.
    ;; The datum is the part that is not a cons (a dotted tail, or the NIL where a value should
    ;; be), not the whole plist, which is a list.
    (unless (consp tail)
      (error 'type-error :datum tail :expected-type 'list))
    (unless (consp (cdr tail))
      (error 'type-error :datum (cdr tail) :expected-type 'cons))
    (let ((indicator (car tail)))
      (when (%member-proper indicator indicator-list)
        (return (values indicator (cadr tail) tail))))))

;;; ============================================================
;;; Association list operations
;;; ============================================================

;;; member, member-if, member-if-not are implemented in C# (Runtime.Member/MemberIf) for performance

;;; assoc, assoc-if, assoc-if-not, rassoc, rassoc-if, rassoc-if-not
;;; are implemented in C# (Runtime.Assoc/AssocIf/Rassoc/RassocIf) for performance

(defun acons (key datum alist)
  (cons (cons key datum) alist))

(defun pairlis (keys data &optional alist)
  (do ((k keys (cdr k))
       (d data (cdr d))
       (result alist (cons (cons (car k) (car d)) result)))
      ((null k) result)))

;;; ============================================================
;;; Set operations
;;; ============================================================

;;; ADJOIN lives in C# (Runtime.AdjoinFull and its 2/4/6-arg direct entries).
;;; A &key Lisp defun gets no typed direct delegate, so every (adjoin item list
;;; :test ...), which is what PUSHNEW expands into, went through the variadic
;;; XEP and an args array.

;;; Helper: test if item (already key-applied) is in list using test/test-not/key
;;; Calls (test item (key x)): item is first arg
(defun %set-member (item list test test-not key)
  (dolist (x list nil)
    (let ((k (funcall key x)))
      (when (if test-not
                (not (funcall test-not item k))
                (funcall test item k))
        (return t)))))

;;; Like %set-member but calls (test (key x) item): item is second arg
(defun %set-member-rev (item list test test-not key)
  (dolist (x list nil)
    (let ((k (funcall key x)))
      (when (if test-not
                (not (funcall test-not k item))
                (funcall test k item))
        (return t)))))

;;; The set functions all have the same shape: walk LIST1 and ask whether each
;;; element is in LIST2. Asking used to always go through %SET-MEMBER, which
;;; takes five arguments -- and a five-argument call to a *named* function
;;; allocates an array to record its call frame (the frame keeps its first four
;;; arguments in inline slots and has nowhere to put a fifth). That was 64 bytes
;;; per element of LIST1, on functions that otherwise cost only their result:
;;; (subsetp l5 l5), which builds nothing at all, cost 368 bytes.
;;;
;;; With no :TEST, :TEST-NOT or :KEY -- which is how these are nearly always
;;; called -- the question is exactly what MEMBER answers, and MEMBER is a C#
;;; builtin with a two-argument direct entry. The supplied-p flags decide, so
;;; passing :TEST #'EQL explicitly still takes the general path rather than
;;; being second-guessed.

;;; A long LIST2 is indexed in a hash table when the test is EQL, EQUAL or EQUALP (the
;;; default, or given as #'eql / 'eql and so on) and there is no :TEST-NOT: membership
;;; is then a lookup instead of a walk of LIST2 per element of LIST1 (quadratic). The
;;; answers are the same, and so is the order of the results, which comes from LIST1.
(defun %set-list-longer-p (list)
  ;; More than 16 conses in a proper list; a dotted or circular list is false.
  (do ((slow list) (fast list) (n 0))
      (nil)
    (when (null fast) (return (> n 16)))
    (unless (consp fast) (return nil))
    (setq fast (cdr fast))
    (incf n)
    (when (eq fast slow) (return nil))
    (when (null fast) (return (> n 16)))
    (unless (consp fast) (return nil))
    (setq fast (cdr fast))
    (setq slow (cdr slow))
    (incf n)
    (when (eq fast slow) (return nil))))

(defun %set-index (list2 test test-not key)
  ;; A dotted or circular LIST2 is left to the walk, which only errors when it gets that far.
  (when (and (null test-not) (consp list2) (%set-list-longer-p list2))
    (let ((kind (cond ((or (eq test #'eql) (eq test 'eql)) 'eql)
                      ((or (eq test #'equal) (eq test 'equal)) 'equal)
                      ((or (eq test #'equalp) (eq test 'equalp)) 'equalp))))
      (when kind
        (let ((table (%set-index-new kind (length list2))))
          (dolist (y list2 table)
            (%set-index-add table (funcall key y))))))))

(defun %set-has (index item)
  (%set-index-has index item))

(defun %check-set-list (list2)
  "The second list of a set operation is a list even when the first is empty and the
   operation never looks at it."
  (unless (listp list2)
    (error 'type-error :datum list2 :expected-type 'list))
  list2)

(defun union (list1 list2 &key (test nil test-p) test-not (key nil key-p))
  (%check-set-keys "UNION" test test-not key)
  (%check-set-list list2)
  (let ((result (copy-list list2)))
    (if (or test-p test-not key-p)
        (let* ((test (if test-p test #'eql))
               (key (or key #'identity))
               (index (%set-index list2 test test-not key)))
          (dolist (x list1 result)
            (unless (if index
                        (%set-has index (funcall key x))
                        (%set-member (funcall key x) list2 test test-not key))
              (push x result))))
        (let ((index (%set-index list2 #'eql nil #'identity)))
          (dolist (x list1 result)
            (unless (if index (%set-has index x) (member x list2))
              (push x result)))))))

(defun nunion (list1 list2 &key (test nil test-p) test-not (key nil key-p))
  (%check-set-keys "NUNION" test test-not key)
  (if (or test-p test-not key-p)
      (progn
        (%check-set-list list2)
        (let* ((test (if test-p test #'eql))
               (key (or key #'identity))
               (result (copy-list list2))
               (index (%set-index list2 test test-not key)))
          (dolist (x list1 result)
            (unless (if index
                        (%set-has index (funcall key x))
                        (%set-member (funcall key x) list2 test test-not key))
              (push x result)))))
      (union list1 list2)))

(defun intersection (list1 list2 &key (test nil test-p) test-not (key nil key-p))
  (%check-set-keys "INTERSECTION" test test-not key)
  (%check-set-list list2)
  (let ((result nil))
    (if (or test-p test-not key-p)
        (let* ((test (if test-p test #'eql))
               (key (or key #'identity))
               (index (%set-index list2 test test-not key)))
          (dolist (x list1 (nreverse result))
            (when (if index
                      (%set-has index (funcall key x))
                      (%set-member (funcall key x) list2 test test-not key))
              (push x result))))
        (let ((index (%set-index list2 #'eql nil #'identity)))
          (dolist (x list1 (nreverse result))
            (when (if index (%set-has index x) (member x list2))
              (push x result)))))))

(defun nintersection (list1 list2 &key (test nil test-p) test-not (key nil key-p))
  (%check-set-keys "NINTERSECTION" test test-not key)
  (if (or test-p test-not key-p)
      (progn
        (%check-set-list list2)
        (let* ((test (if test-p test #'eql))
               (key (or key #'identity))
               (result nil)
               (index (%set-index list2 test test-not key)))
          (dolist (x list1 (nreverse result))
            (when (if index
                      (%set-has index (funcall key x))
                      (%set-member (funcall key x) list2 test test-not key))
              (push x result)))))
      (intersection list1 list2)))

(defun set-difference (list1 list2 &key (test nil test-p) test-not (key nil key-p))
  (%check-set-keys "SET-DIFFERENCE" test test-not key)
  (%check-set-list list2)
  (let ((result nil))
    (if (or test-p test-not key-p)
        (let* ((test (if test-p test #'eql))
               (key (or key #'identity))
               (index (%set-index list2 test test-not key)))
          (dolist (x list1 (nreverse result))
            (unless (if index
                        (%set-has index (funcall key x))
                        (%set-member (funcall key x) list2 test test-not key))
              (push x result))))
        (let ((index (%set-index list2 #'eql nil #'identity)))
          (dolist (x list1 (nreverse result))
            (unless (if index (%set-has index x) (member x list2))
              (push x result)))))))

(defun nset-difference (list1 list2 &key (test nil test-p) test-not (key nil key-p))
  (%check-set-keys "NSET-DIFFERENCE" test test-not key)
  (if (or test-p test-not key-p)
      (progn
        (%check-set-list list2)
        (let* ((test (if test-p test #'eql))
               (key (or key #'identity))
               (result nil)
               (index (%set-index list2 test test-not key)))
          (dolist (x list1 (nreverse result))
            (unless (if index
                        (%set-has index (funcall key x))
                        (%set-member (funcall key x) list2 test test-not key))
              (push x result)))))
      (set-difference list1 list2)))

(defun set-exclusive-or (list1 list2 &key (test nil test-p) test-not (key nil key-p))
  (%check-set-keys "SET-EXCLUSIVE-OR" test test-not key)
  (%check-set-list list2)
  ;; The second pass keeps list1's key as the first test argument.
  (let ((result nil))
    (if (or test-p test-not key-p)
        (let* ((test (if test-p test #'eql))
               (key (or key #'identity))
               (index2 (%set-index list2 test test-not key))
               (index1 (%set-index list1 test test-not key)))
          (dolist (x list1)
            (unless (if index2
                        (%set-has index2 (funcall key x))
                        (%set-member (funcall key x) list2 test test-not key))
              (push x result)))
          (dolist (x list2)
            (unless (if index1
                        (%set-has index1 (funcall key x))
                        (%set-member-rev (funcall key x) list1 test test-not key))
              (push x result))))
        (let ((index2 (%set-index list2 #'eql nil #'identity))
              (index1 (%set-index list1 #'eql nil #'identity)))
          (dolist (x list1)
            (unless (if index2 (%set-has index2 x) (member x list2)) (push x result)))
          (dolist (x list2)
            (unless (if index1 (%set-has index1 x) (member x list1)) (push x result)))))
    result))

(defun nset-exclusive-or (list1 list2 &key (test nil test-p) test-not (key nil key-p))
  (%check-set-keys "NSET-EXCLUSIVE-OR" test test-not key)
  (if (or test-p test-not key-p)
      (progn
        (%check-set-list list2)
        (let* ((test (if test-p test #'eql))
               (key (or key #'identity))
               (result nil)
               (index2 (%set-index list2 test test-not key))
               (index1 (%set-index list1 test test-not key)))
          (dolist (x list1)
            (unless (if index2
                        (%set-has index2 (funcall key x))
                        (%set-member (funcall key x) list2 test test-not key))
              (push x result)))
          (dolist (x list2)
            (unless (if index1
                        (%set-has index1 (funcall key x))
                        (%set-member-rev (funcall key x) list1 test test-not key))
              (push x result)))
          result))
      (set-exclusive-or list1 list2)))

(defun subsetp (list1 list2 &key (test nil test-p) test-not (key nil key-p))
  (%check-set-keys "SUBSETP" test test-not key)
  (%check-set-list list2)
  (if (or test-p test-not key-p)
      (let* ((test (if test-p test #'eql))
             (key (or key #'identity))
             (index (%set-index list2 test test-not key)))
        (dolist (x list1 t)
          (unless (if index
                      (%set-has index (funcall key x))
                      (%set-member (funcall key x) list2 test test-not key))
            (return nil))))
      (let ((index (%set-index list2 #'eql nil #'identity)))
        (dolist (x list1 t)
          (unless (if index (%set-has index x) (member x list2))
            (return nil))))))

;;; ============================================================
;;; Tree operations
;;; ============================================================

;;; The CDR chain is walked by the loop; only the CAR recurses.
(defun %tree-equal-1 (a b test test-not)
  (loop
    (cond ((consp a)
           (unless (consp b) (return nil))
           (unless (%tree-equal-1 (car a) (car b) test test-not) (return nil))
           (setq a (cdr a) b (cdr b)))
          (t
           (return (and (not (consp b))
                        (if test-not
                            (not (funcall test-not a b))
                            (if (funcall test a b) t nil))))))))

(defun tree-equal (tree1 tree2 &key (test #'eql test-p) test-not)
  (when (and test-p test test-not) (error "TREE-EQUAL: both :TEST and :TEST-NOT were supplied"))
  (%tree-equal-1 tree1 tree2 (or test #'eql) test-not))

;;; PROBE answers (values replacement t) or (values nil nil); only the CAR recurses.
(defun %subst-walk (tree probe)
  (labels ((walk (base)
             (let ((cur base) (head nil) (tail nil) (cut nil) (started nil))
               (labels ((extend (value)
                          (let ((cell (cons value nil)))
                            (if tail (rplacd tail cell) (setq head cell))
                            (setq tail cell)
                            cell))
                        (prefix (up-to)
                          (do ((c base (cdr c)))
                              ((eq c up-to))
                            (extend (car c)))))
                 (loop
                   (multiple-value-bind (r hit) (funcall probe cur)
                     (when hit
                       (unless started
                         (prefix cur)
                         (setq started t))
                       (if tail (rplacd tail r) (setq head r))
                       (return-from walk (or head r))))
                   (if (consp cur)
                       (let* ((new-car (walk (car cur)))
                              (changed (not (eq new-car (car cur)))))
                         (unless started
                           (when changed
                             (prefix cur)
                             (setq started t)))
                         (when started
                           (let ((cell (extend new-car)))
                             (when changed
                               (setq cut (cons cell cur)))))
                         (setq cur (cdr cur)))
                       (if started
                           (progn
                             (rplacd tail cur)
                             (when cut
                               (rplacd (car cut) (cdr (cdr cut))))
                             (return-from walk head))
                           (return-from walk base))))))))
    (walk tree)))

(defun %nsubst-walk (tree probe)
  (labels ((walk (node)
             (let ((cur node) (prev nil))
               (loop
                 (multiple-value-bind (r hit) (funcall probe cur)
                   (when hit
                     (if prev
                         (progn (rplacd prev r) (return-from walk node))
                         (return-from walk r))))
                 (if (consp cur)
                     (let ((new-car (walk (car cur))))
                       (unless (eq new-car (car cur))
                         (rplaca cur new-car))
                       (setq prev cur)
                       (setq cur (cdr cur)))
                     (return-from walk node))))))
    (walk tree)))

(defun subst (new old tree &key (test #'eql test-p) test-not (key #'identity))
  (when (and test-p test test-not) (error "SUBST: both :TEST and :TEST-NOT were supplied"))
  (let ((key (or key #'identity)))
    (if (%tree-small-p tree)
      (labels ((s (node)
                 (let ((k (funcall key node)))
                   (if (if test-not
                           (not (funcall test-not old k))
                           (funcall test old k))
                       new
                       (if (consp node)
                           (let ((new-car (s (car node)))
                                 (new-cdr (s (cdr node))))
                             (if (and (eq new-car (car node))
                                      (eq new-cdr (cdr node)))
                                 node
                                 (cons new-car new-cdr)))
                           node)))))
        (s tree))
        (%subst-walk
         tree
         (lambda (node)
           (let ((k (funcall key node)))
             (if (if test-not
                     (not (funcall test-not old k))
                     (funcall test old k))
                 (values new t)
                 (values nil nil))))))))

(defun nsubst (new old tree &key (test #'eql test-p) test-not (key #'identity))
  (when (and test-p test test-not) (error "NSUBST: both :TEST and :TEST-NOT were supplied"))
  ;; Destructive: the tree is mutated in place.
  (let ((key (or key #'identity)))
    (%nsubst-walk
     tree
     (lambda (node)
       (let ((k (funcall key node)))
         (if (if test-not
                 (not (funcall test-not old k))
                 (funcall test old k))
             (values new t)
             (values nil nil)))))))

(defun subst-if (new predicate tree &key (key #'identity))
  (let ((key (or key #'identity)))
    (if (%tree-small-p tree)
      (labels ((s (node)
                 (if (funcall predicate (funcall key node))
                     new
                     (if (consp node)
                         (let ((new-car (s (car node)))
                               (new-cdr (s (cdr node))))
                           (if (and (eq new-car (car node))
                                    (eq new-cdr (cdr node)))
                               node
                               (cons new-car new-cdr)))
                         node))))
        (s tree))
        (%subst-walk
         tree
         (lambda (node)
           (if (funcall predicate (funcall key node))
               (values new t)
               (values nil nil)))))))

(defun nsubst-if (new predicate tree &key (key #'identity))
  (let ((key (or key #'identity)))
    (%nsubst-walk
     tree
     (lambda (node)
       (if (funcall predicate (funcall key node))
           (values new t)
           (values nil nil))))))

(defun subst-if-not (new predicate tree &key (key #'identity))
  (let ((key (or key #'identity)))
    (if (%tree-small-p tree)
      (labels ((s (node)
                 (if (not (funcall predicate (funcall key node)))
                     new
                     (if (consp node)
                         (let ((new-car (s (car node)))
                               (new-cdr (s (cdr node))))
                           (if (and (eq new-car (car node))
                                    (eq new-cdr (cdr node)))
                               node
                               (cons new-car new-cdr)))
                         node))))
        (s tree))
        (%subst-walk
         tree
         (lambda (node)
           (if (funcall predicate (funcall key node))
               (values nil nil)
               (values new t)))))))

(defun nsubst-if-not (new predicate tree &key (key #'identity))
  (let ((key (or key #'identity)))
    (%nsubst-walk
     tree
     (lambda (node)
       (if (funcall predicate (funcall key node))
           (values nil nil)
           (values new t))))))

(defun sublis (alist tree &key (test #'eql test-p) test-not (key #'identity))
  (when (and test-p test test-not) (error "SUBLIS: both :TEST and :TEST-NOT were supplied"))
  (let ((key (or key #'identity)))
    (if (%tree-small-p tree)
      (labels ((s (node)
                 (let* ((k (funcall key node))
                        (pair (if test-not
                                  (assoc k alist :test-not test-not)
                                  (assoc k alist :test test))))
                   (if pair
                       (cdr pair)
                       (if (consp node)
                           (let ((new-car (s (car node)))
                                 (new-cdr (s (cdr node))))
                             (if (and (eq new-car (car node))
                                      (eq new-cdr (cdr node)))
                                 node
                                 (cons new-car new-cdr)))
                           node)))))
        (s tree))
        (%subst-walk
         tree
         (lambda (node)
           (let* ((k (funcall key node))
                  (pair (if test-not
                            (assoc k alist :test-not test-not)
                            (assoc k alist :test test))))
             (if pair (values (cdr pair) t) (values nil nil))))))))

(defun nsublis (alist tree &key (test #'eql test-p) test-not (key #'identity))
  (when (and test-p test test-not) (error "NSUBLIS: both :TEST and :TEST-NOT were supplied"))
  ;; Destructive: callers may discard the value.
  (let ((key (or key #'identity)))
    (%nsubst-walk
     tree
     (lambda (node)
       (let* ((k (funcall key node))
              (pair (if test-not
                        (assoc k alist :test-not test-not)
                        (assoc k alist :test test))))
         (if pair (values (cdr pair) t) (values nil nil)))))))

;;; ============================================================
;;; Miscellaneous
;;; ============================================================

(defun %seq-to-list (s)
  "Convert any sequence to a list."
  (cond
    ((listp s) s)
    (t (let ((r nil))
         (dotimes (i (length s) (nreverse r))
           (push (elt s i) r))))))

(defun %base-string-type-p (rt)
  (let ((name (if (consp rt) (car rt) rt)))
    (and (symbolp name)
         (or (member (symbol-name name) '("BASE-STRING" "SIMPLE-BASE-STRING") :test #'string=)
             (and (string= (symbol-name name) "VECTOR") (consp rt) (consp (cdr rt))
                  (symbolp (cadr rt))
                  (member (symbol-name (cadr rt)) '("BASE-CHAR" "STANDARD-CHAR") :test #'string=)))
         t)))

(defun %map-rt-category (rt)
  "Return :string, :vector, :bit-vector, :list, :nil, or :unknown for a type specifier."
  (let* ((base (if (consp rt) (car rt) rt))
         (name (if (symbolp base) (symbol-name base) nil)))
    (cond
      ((null rt) :nil)
      ((null name) :unknown)
      ((member name '("STRING" "SIMPLE-STRING" "BASE-STRING" "SIMPLE-BASE-STRING") :test #'string=) :string)
      ;; (vector character) and similar char-vector types -> :string
      ((and (string= name "VECTOR") (consp rt) (consp (cdr rt))
            (symbolp (cadr rt))
            (member (symbol-name (cadr rt)) '("CHARACTER" "BASE-CHAR" "STANDARD-CHAR") :test #'string=))
       :string)
      ((member name '("BIT-VECTOR" "SIMPLE-BIT-VECTOR") :test #'string=) :bit-vector)
      ((member name '("VECTOR" "SIMPLE-VECTOR" "ARRAY" "SIMPLE-ARRAY") :test #'string=) :vector)
      ((member name '("LIST" "CONS") :test #'string=) :list)
      ((string= name "NULL") :null)
      (t :unknown))))

(defun %coerce-to-rt-vector (list rt)
  "LIST as a vector of the element type the vector result type RT names:
   (vector fixnum), (simple-array fixnum (*)) and the like. A bare VECTOR,
   SIMPLE-VECTOR or an element type of * gives a general vector."
  (let* ((base (if (consp rt) (symbol-name (car rt)) ""))
         (etype (if (and (consp rt) (consp (cdr rt))
                         (not (string= base "SIMPLE-VECTOR")))
                    (cadr rt)
                    t)))
    (if (or (eq etype t)
            (and (symbolp etype) (string= (symbol-name etype) "*")))
        (coerce list 'vector)
        (coerce list (list 'vector etype)))))

(defun %check-vector-result-length (result-type result)
  "Check RESULT's length and rank against a VECTOR/ARRAY result type."
  (when (and (consp result-type) (consp (cdr result-type)) (consp (cddr result-type)))
    (let* ((base-name (symbol-name (car result-type)))
           (arrayp (member base-name '("ARRAY" "SIMPLE-ARRAY") :test #'string=))
           (spec (caddr result-type))
           (required-length
             (cond ((not arrayp) (and (integerp spec) spec))
                   ((and (consp spec) (integerp (car spec)) (null (cdr spec)))
                    (car spec))
                   (t nil))))
      (when (and arrayp (integerp spec) (/= spec 1))
        (error 'type-error :datum result :expected-type result-type))
      (when (and required-length (/= (length result) required-length))
        (error 'type-error :datum result :expected-type result-type)))))

(defun %check-string-result-length (result-type result)
  "Check RESULT's length against a fixed-length string or character-vector result type."
  (let* ((base (if (consp result-type) (car result-type) result-type))
         (name (and (symbolp base) (symbol-name base)))
         (len (cond
                ((null name) nil)
                ((member name '("STRING" "SIMPLE-STRING" "BASE-STRING" "SIMPLE-BASE-STRING")
                         :test #'string=)
                 (and (consp result-type) (consp (cdr result-type))
                      (integerp (cadr result-type))
                      (cadr result-type)))
                ((string= name "VECTOR")
                 (let ((et (and (consp result-type) (consp (cdr result-type))
                                (cadr result-type)))
                       (l (and (consp result-type) (consp (cdr result-type))
                               (consp (cddr result-type)) (caddr result-type))))
                   (when (and (symbolp et)
                              (member (symbol-name et)
                                      '("CHARACTER" "BASE-CHAR" "STANDARD-CHAR")
                                      :test #'string=)
                              (integerp l))
                     l)))
                (t nil))))
    (when (and len (/= (length result) len))
      (error 'type-error :datum result :expected-type result-type))))

(defun %map-cursor-ended (cur)
  (cond ((consp cur) nil)
        ((null cur) t)
        (t (error 'type-error :datum cur :expected-type 'list))))

(defun map (result-type function &rest sequences)
  (%check-function-designator "MAP" "the function" function)
  (when (null sequences)
    (error 'program-error :format-control "MAP: wrong number of arguments: 2 (expected at least 3)"))
  ;; One list, vector or string, a function object, and a NIL / LIST / VECTOR result: built in the runtime.
  (when (null (cdr sequences))
    (let ((fast (%map1-fast result-type function (car sequences))))
      (unless (eq fast :%no) (return-from map fast))))
  (let* ((result-type (if result-type (%typexpand-full result-type) result-type))
         (result nil)
         (cat (%map-rt-category result-type)))
    (cond
      ;; One sequence, which is nearly every call: walk it and call the function
      ;; directly. The parallel path below builds an argument list per element,
      ;; reverses it and APPLYs it.
      ((and sequences (null (cdr sequences)))
       (let ((seq (car sequences)))
         (if (listp seq)
             (dolist (x seq) (push (funcall function x) result))
             (dotimes (i (length seq))
               (push (funcall function (elt seq i)) result)))))
      ;; Two sequences: the shape the rest of the calls have. Walk both with
      ;; plain cursors -- no argument list, no APPLY, and nothing rebuilt per
      ;; element.
      ((and sequences (cdr sequences) (null (cddr sequences)))
       (let ((a (%seq-to-list (first sequences)))
             (b (%seq-to-list (second sequences))))
         (loop
           (when (or (%map-cursor-ended a) (%map-cursor-ended b)) (return))
           (push (funcall function (car a) (car b)) result)
           (setq a (cdr a))
           (setq b (cdr b)))))
      (t
       ;; Three or more: step through them in parallel. SEQ-LISTS is built here,
       ;; so the cursors are advanced in place rather than rebuilding the whole
       ;; list of them for every element.
       (let ((seq-lists (mapcar #'%seq-to-list sequences)))
         (block outer
           (loop
             (let ((args nil))
               (do ((c seq-lists (cdr c))) ((null c))
                 (when (%map-cursor-ended (car c)) (return-from outer)))
               (do ((c seq-lists (cdr c))) ((null c))
                 (push (caar c) args))
               (push (apply function (nreverse args)) result)
               (do ((c seq-lists (cdr c))) ((null c))
                 (setf (car c) (cdar c)))))))))
    (setq result (nreverse result))
    (cond
      ((eq cat :nil) nil)
      ((eq cat :null) (if result (error 'type-error :datum result :expected-type 'null) nil))
      ((eq cat :string)
       (%check-string-result-length result-type result)
       (coerce result (if (%base-string-type-p result-type) 'base-string 'string)))
      ((eq cat :bit-vector)
       (when (and (consp result-type) (consp (cdr result-type)) (integerp (cadr result-type))
                  (/= (length result) (cadr result-type)))
         (error 'type-error :datum result :expected-type result-type))
       (coerce result 'bit-vector))
      ((eq cat :vector)
       ;; Check the compound size constraint. The third element means
       ;; different things per base type (CLHS): (vector elt N), N is a
       ;; LENGTH; (array elt N) / (simple-array elt N), N is a RANK, and
       ;; a length constraint is spelled (simple-array elt (N)). SBCL's
       ;; perfectly-hashable maps into (simple-array (unsigned-byte 32) 1);
       ;; rank 1, any length.
       (%check-vector-result-length result-type result)
       (%coerce-to-rt-vector result result-type))
      ((eq cat :list)
       result)
      (t
       ;; Unknown/compound type (e.g. (or (vector t 5) (vector t 10)))
       ;; Use subtypep fallback like merge does.
       (multiple-value-bind (sub-list ok1) (subtypep result-type 'list)
         (multiple-value-bind (sub-string ok2) (subtypep result-type 'string)
           (multiple-value-bind (sub-vector ok3) (subtypep result-type 'vector)
             (let ((res (cond
                          ((and ok1 sub-list) result)
                          ((and ok2 sub-string) (coerce result 'string))
                          ((and ok3 sub-vector)
                           ;; For OR types, verify all vector components share the same
                           ;; element type; if they differ the type is ambiguous (MAP.ERROR.10).
                           (when (and (consp result-type) (eq (car result-type) 'or))
                             (let ((first-etype :none))
                               (dolist (sub (cdr result-type))
                                 (let ((etype
                                        (cond
                                          ((and (consp sub) (symbolp (car sub))
                                                (member (symbol-name (car sub))
                                                        '("VECTOR" "SIMPLE-VECTOR") :test #'string=))
                                           (if (and (consp (cdr sub)) (not (eq (cadr sub) '*)))
                                               (cadr sub) 't))
                                          ((and (symbolp sub)
                                                (member (symbol-name sub)
                                                        '("BIT-VECTOR" "SIMPLE-BIT-VECTOR") :test #'string=))
                                           'bit)
                                          ((and (consp sub) (symbolp (car sub))
                                                (member (symbol-name (car sub))
                                                        '("BIT-VECTOR" "SIMPLE-BIT-VECTOR") :test #'string=))
                                           'bit)
                                          (t nil))))
                                   (when etype
                                     (if (eq first-etype :none)
                                         (setq first-etype etype)
                                       (unless (let ((u1 (upgraded-array-element-type etype))
                                                     (u2 (upgraded-array-element-type first-etype)))
                                                 (and (subtypep u1 u2) (subtypep u2 u1)))
                                         (error 'type-error :datum result-type
                                                :expected-type 'sequence))))))))
                           (coerce result 'vector))
                          (t (error 'type-error :datum result-type
                                    :expected-type 'sequence)))))
               (unless (typep res result-type)
                 (error 'type-error :datum res :expected-type result-type))
               res))))))))

(defun complement (function)
  (unless (functionp function)
    (error 'type-error :datum function :expected-type 'function))
  (lambda (&rest args) (not (apply function args))))

(defun %check-declared-type (type value)
  "VALUE, after checking it against TYPE; the check LET and LET* initial values of declared variables get in (SAFETY 3) code."
  ;; A type TYPEP cannot decide ((FUNCTION ...), an undefined type) is not a reason to fail.
  (unless (handler-case (typep value type) (error () t))
    (error 'type-error :datum value :expected-type type))
  value)

(defun constantly (value)
  (lambda (&rest args) value))

;;; ============================================================
;;; MAP-INTO
;;; ============================================================

(defun map-into (result function &rest sequences)
  "Destructively modify RESULT by applying FUNCTION to elements of SEQUENCES."
  (when (null result) (return-from map-into nil))
  ;; For fill-pointer vectors, use total array capacity as bound.
  ;; List arguments are walked with a cursor each, and a list RESULT with a
  ;; tail: indexing them with NTHCDR / ELT made every call quadratic.
  (let* ((has-fp (and (vectorp result) (array-has-fill-pointer-p result)))
         (result-cap (if has-fp (array-total-size result) (length result)))
         (rtail (if (listp result) result nil))
         (n 0))
    (macrolet ((store (val)
                 `(let ((v ,val))
                    (if rtail
                        (progn (setf (car rtail) v) (setq rtail (cdr rtail)))
                        ;; AREF, not ELT: it ignores the fill pointer.
                        (setf (aref result n) v)))))
      (if (and sequences (null (cdr sequences)))
          ;; One source sequence: no argument list per element.
          (let* ((seq (car sequences))
                 (seq-list-p (listp seq))
                 (tail seq)
                 (limit (if seq-list-p result-cap (min result-cap (length seq)))))
            (loop
              (when (>= n limit) (return))
              (when (and seq-list-p (null tail)) (return))
              (store (funcall function (if seq-list-p (pop tail) (aref seq n))))
              (incf n)))
          ;; CURSORS holds the remaining tail of each list argument (vectors
          ;; are indexed by N and keep their own entry unchanged).
          (let ((cursors (copy-list sequences)))
            (loop
              (when (>= n result-cap) (return))
              (let ((args nil)
                    (done nil))
                (do ((c cursors (cdr c)))
                    ((null c))
                  (let ((cur (car c)))
                    (if (listp cur)
                        (if (null cur)
                            (progn (setq done t) (return))
                            (progn (push (car cur) args) (setf (car c) (cdr cur))))
                        (if (>= n (length cur))
                            (progn (setq done t) (return))
                            (push (aref cur n) args)))))
                (when done (return))
                (store (apply function (nreverse args))))
              (incf n)))))
    ;; Update fill pointer to reflect number of elements written
    (when has-fp
      (setf (fill-pointer result) n))
    result))

;; Direct entries for MAP and MAP-INTO: the one- and two-sequence walks happen
;; before their &rest list is built. Defined after both functions.
(%attach-map-fast-paths #'map #'map-into #'mapc)

;;; ============================================================
;;; MERGE
;;; ============================================================

(defun %seq-to-list (seq)
  (if (listp seq) seq
      (let ((result nil))
        (dotimes (i (length seq) (nreverse result))
          (push (elt seq i) result)))))

(defun merge (result-type seq1 seq2 predicate &key (key #'identity))
  (if (and (eq result-type 'list) (listp seq1) (listp seq2))
      (%merge-list-fast seq1 seq2 predicate (or key #'identity))
      (let* ((key (or key #'identity))
             (l1 (%seq-to-list seq1))
             (l2 (%seq-to-list seq2))
             (result nil))
        (loop
          (cond
            ((null l1)
             (setq result (nreconc result l2))
             (return))
            ((null l2)
             (setq result (nreconc result l1))
             (return))
            ((funcall predicate (funcall key (car l2)) (funcall key (car l1)))
             (push (car l2) result)
             (setq l2 (cdr l2)))
            (t
             (push (car l1) result)
             (setq l1 (cdr l1)))))
        (let ((cat (%map-rt-category result-type)))
      (cond
        ((eq cat :nil) nil)
        ((eq cat :null) (if result (error 'type-error :datum result :expected-type 'null) nil))
        ((eq cat :list)
         result)
        ((eq cat :string)
         (%check-string-result-length result-type result)
         (coerce result (if (%base-string-type-p result-type) 'base-string 'string)))
        ((eq cat :bit-vector)
         ;; Check compound size constraint: (bit-vector n)
         (when (and (consp result-type) (consp (cdr result-type)) (integerp (cadr result-type))
                    (/= (length result) (cadr result-type)))
           (error 'type-error :datum result :expected-type result-type))
         (coerce result 'bit-vector))
        ((eq cat :vector)
         (%check-vector-result-length result-type result)
         (%coerce-to-rt-vector result result-type))
        (t
         ;; Unknown/compound type (e.g. (or (vector t 5) (vector t 10)))
         (multiple-value-bind (sub-list ok1) (subtypep result-type 'list)
           (multiple-value-bind (sub-string ok2) (subtypep result-type 'string)
             (multiple-value-bind (sub-vector ok3) (subtypep result-type 'vector)
               (let ((res (cond
                            ((and ok1 sub-list) result)
                            ((and ok2 sub-string) (coerce result 'string))
                            ((and ok3 sub-vector) (coerce result 'vector))
                            (t (error 'type-error :datum result-type
                                      :expected-type 'sequence)))))
                 (unless (typep res result-type)
                   (error 'type-error :datum res :expected-type result-type))
                 res))))))))))

;;; ============================================================
;;; MISMATCH
;;; ============================================================

;;; mismatch is implemented in C# (Runtime.MismatchFull)

;;; ============================================================
;;; FILL
;;; ============================================================

;;; fill is implemented in C# (Runtime.Fill) for performance

;;; Helper for (setf (subseq seq start end) new-seq)
(defun %set-subseq (sequence start end new-sequence)
  (let* ((len (length sequence))
         (e (or end len)))
    (do ((i start (1+ i))
         (j 0 (1+ j)))
        ((or (>= i e) (>= j (length new-sequence))))
      (setf (elt sequence i) (elt new-sequence j))))
  new-sequence)

;;; ============================================================
;;; MAKE-SEQUENCE
;;; ============================================================

(defun %typexpand-full (type)
  "Recursively expand deftype aliases until no further expansion possible.
Also expands element types within compound type specifiers like (VECTOR etype size)."
  ;; First expand the top-level alias
  (loop
    (let* ((result (typexpand-1 type))
           (expanded (car result))
           (did-expand (cdr result)))
      (if (eq did-expand 'nil)
          (return)
          (setq type expanded))))
  ;; For compound types like (VECTOR etype size), also expand the element type
  (when (and (consp type) (symbolp (car type)))
    (let ((head-name (symbol-name (car type))))
      (when (member head-name '("VECTOR" "ARRAY" "SIMPLE-ARRAY" "SIMPLE-VECTOR") :test #'string=)
        (when (and (consp (cdr type)) (not (eq (cadr type) '*)))
          (let ((expanded-etype (%typexpand-full (cadr type))))
            (setq type (list* (car type) expanded-etype (cddr type))))))))
  type)

(defun %make-sequence-default-element (etype)
  "An element of ETYPE to fill a vector with when MAKE-SEQUENCE is given no :INITIAL-ELEMENT."
  (let ((candidates (list 0 0.0 0d0 (code-char 0) #\Space (complex 0d0 0d0) (complex 0.0 0.0) nil t)))
    (or (find-if (lambda (x) (typep x etype)) candidates)
        (and (consp etype) (member (car etype) '(integer mod unsigned-byte signed-byte))
             (cond ((eq (car etype) 'integer)
                    (let ((lo (if (consp (cdr etype)) (cadr etype) '*)))
                      (cond ((integerp lo) lo) ((and (consp lo) (integerp (car lo))) (1+ (car lo))) (t 0))))
                   (t 0)))
        (and (consp etype) (member (car etype) '(member eql)) (if (eq (car etype) 'eql) (cadr etype) (cadr etype)))
        (and (consp etype) (member (car etype) '(double-float float real single-float short-float long-float rational))
             (let ((lo (and (consp (cdr etype)) (cadr etype))))
               (cond ((realp lo) (if (eq (car etype) 'double-float) (coerce lo 'double-float) (if (rationalp lo) lo (coerce lo 'single-float))))
                     (t 0))))
        nil)))

(defun make-sequence (type length &key (initial-element nil ie-p))
  (let* ((type (%typexpand-full type))
         (base-type (if (consp type) (car type) type))
         (base-name (when (symbolp base-type) (symbol-name base-type))))
    (cond
      ;; LIST types
      ((member base-name '("LIST") :test #'string=)
       (make-list length :initial-element initial-element))
      ;; NULL: only length 0 is valid
      ((string= base-name "NULL")
       (if (= length 0) nil
           (error 'type-error :datum length :expected-type '(integer 0 0))))
      ;; CONS type: non-empty list (length=0 is invalid)
      ((string= base-name "CONS")
       (if (= length 0)
           (error 'type-error :datum length :expected-type '(integer 1 *))
           (make-list length :initial-element initial-element)))
      ;; String types
      ((member base-name '("STRING" "SIMPLE-STRING" "BASE-STRING" "SIMPLE-BASE-STRING") :test #'string=)
       ;; Check size constraint: (string n)
       (when (and (consp type) (consp (cdr type)) (integerp (cadr type)) (/= length (cadr type)))
         (error 'type-error :datum length :expected-type type))
       (when (and ie-p (not (characterp initial-element)))
         (error 'type-error :datum initial-element :expected-type 'character))
       (make-string length :initial-element (if ie-p initial-element #\Space)
                           :element-type (if (member base-name '("BASE-STRING" "SIMPLE-BASE-STRING")
                                                     :test #'string=)
                                             'base-char
                                             'character)))
      ;; Bit-vector types
      ((member base-name '("BIT-VECTOR" "SIMPLE-BIT-VECTOR") :test #'string=)
       ;; Check size constraint: (bit-vector n)
       (when (and (consp type) (consp (cdr type)) (integerp (cadr type)) (/= length (cadr type)))
         (error 'type-error :datum length :expected-type type))
       (make-array length :element-type 'bit :initial-element (if ie-p initial-element 0)))
      ;; Vector types (possibly with element type)
      ((member base-name '("VECTOR" "SIMPLE-VECTOR" "ARRAY" "SIMPLE-ARRAY") :test #'string=)
       ;; Size constraint: (vector etype n) and (simple-vector n) give a length.
       ;; For ARRAY / SIMPLE-ARRAY the third element is a dimension spec: an
       ;; integer there is a rank, and (n) is a length.
       (let* ((svp (string= base-name "SIMPLE-VECTOR"))
              (spec (cond ((not (consp type)) '*)
                          (svp (if (consp (cdr type)) (cadr type) '*))
                          ((and (consp (cdr type)) (consp (cddr type))) (caddr type))
                          (t '*)))
              (required
                (if (member base-name '("ARRAY" "SIMPLE-ARRAY") :test #'string=)
                    (cond ((eq spec '*) nil)
                          ((eql spec 1) nil)
                          ((and (consp spec) (null (cdr spec)))
                           (if (integerp (car spec)) (car spec) nil))
                          (t (error 'type-error :datum type :expected-type 'sequence)))
                    (if (integerp spec) spec nil))))
         (when (and required (/= length required))
           (error 'type-error :datum length :expected-type type)))
       (let ((etype (if (and (consp type) (consp (cdr type))
                             (not (string= base-name "SIMPLE-VECTOR")))
                        (cadr type)
                        t)))
         (if (or (eq etype t) (eq etype '*) (and (symbolp etype) (string= (symbol-name etype) "*")))
             (make-array length :initial-element initial-element)
             (make-array length :element-type etype
                         :initial-element (if (or ie-p initial-element) initial-element (%make-sequence-default-element etype))))))
      ;; Sequence is abstract
      ((string= base-name "SEQUENCE")
       (error 'type-error :datum type :expected-type 'sequence))
      (t
       ;; Unknown type: check if it's some known class; otherwise TYPE-ERROR
       (cond
         ((subtypep type 'list)
          (let ((result (make-list length :initial-element initial-element)))
            (unless (typep result type)
              (error 'type-error :datum result :expected-type type))
            result))
         ((subtypep type 'string)
          (let ((result (make-string length :initial-element (or initial-element #\Space)
                                              :element-type (if (subtypep type 'base-string)
                                                                'base-char
                                                                'character))))
            (unless (typep result type)
              (error 'type-error :datum result :expected-type type))
            result))
         ((subtypep type 'vector)
          ;; OR compound vector types are ambiguous for construction
          (when (and (consp type)
                     (let ((h (car type)))
                       (and (symbolp h) (string= (symbol-name h) "OR"))))
            (error 'type-error :datum length :expected-type type))
          ;; A type specifier such as (AND VECTOR (NOT SIMPLE-ARRAY)) that the vector built here is not
          ;; of has no sequence to make. A class (CLASS-OF of a vector) names the vectors in general.
          (let ((vector (make-array length :initial-element initial-element)))
            (unless (or (not (consp type)) (typep vector type))
              (error 'type-error :datum type :expected-type 'sequence))
            vector))
         (t (error 'type-error :datum type :expected-type 'sequence)))))))

;;; ============================================================
;;; REMOVE-DUPLICATES
;;; ============================================================

;;; remove-duplicates, delete-duplicates are implemented in C# (Runtime.RemoveDuplicatesFull)

;;; ============================================================
;;; CLOS initialization protocol
;;; ============================================================

;; change-class is a compiler primitive (see cil-compiler.lisp)

;;; ============================================================
;;; CONSTANTP
;;; ============================================================

(defun constantp (form &optional env)
  (declare (ignore env))
  (cond
    ((and (consp form) (eq (car form) 'quote)) t)
    ((symbolp form) (or (keywordp form) (eq form t) (eq form nil)
                        (symbol-constant-p form)))
    ((consp form) nil)
    (t t)))  ; self-evaluating: numbers, chars, strings, vectors, etc.

;;; ============================================================
;;; Byte operations (BYTE, LDB, DPB, MASK-FIELD, DEPOSIT-FIELD)
;;; ============================================================

(defun byte (size position)
  (unless (typep size '(integer 0 *))
    (error 'type-error :datum size :expected-type '(integer 0 *)))
  (unless (typep position '(integer 0 *))
    (error 'type-error :datum position :expected-type '(integer 0 *)))
  (cons size position))
(defun byte-size (bytespec) (car bytespec))
(defun byte-position (bytespec) (cdr bytespec))

(defun logandc1 (integer1 integer2) (logand (lognot integer1) integer2))
(defun logandc2 (integer1 integer2) (logand integer1 (lognot integer2)))
(defun logorc1 (integer1 integer2) (logior (lognot integer1) integer2))
(defun logorc2 (integer1 integer2) (logior integer1 (lognot integer2)))
(defun logeqv (&rest args)
  (cond ((null args) -1)
        ((null (cdr args))
         (if (integerp (car args))
             (car args)
             (error 'type-error :datum (car args) :expected-type 'integer)))
        (t (let ((r (apply #'logxor args)))
             (if (evenp (length args)) (lognot r) r)))))
(defun lognand (integer1 integer2) (lognot (logand integer1 integer2)))
(defun lognor (integer1 integer2) (lognot (logior integer1 integer2)))
(defun ldb (bytespec integer)
  "Extract SIZE bits of INTEGER at POSITION."
  (let ((size (byte-size bytespec))
        (pos  (byte-position bytespec)))
    (logand (ash integer (- pos))
            (1- (ash 1 size)))))

(defun %ldb-field (integer size pos)
  "What the compiler's (%LDB-FIELD X SIZE POS) computes, for the interpreter: the field of INTEGER."
  (logand (ash integer (- pos)) (1- (ash 1 size))))

(defun %ldb-sized (size pos integer)
  "What the compiler's (%LDB-SIZED SIZE POS X) computes, for the interpreter: (LDB (BYTE SIZE POS) INTEGER)."
  (logand (ash integer (- pos)) (1- (ash 1 size))))

(defun ldb-test (bytespec integer)
  "Return T if LDB of BYTESPEC in INTEGER is nonzero."
  (not (zerop (ldb bytespec integer))))

(defun dpb (value bytespec integer)
  "Deposit VALUE (SIZE bits) into INTEGER at POSITION."
  (let* ((size (byte-size bytespec))
         (pos  (byte-position bytespec))
         (mask (ash (1- (ash 1 size)) pos)))
    (logior (logandc2 integer mask)
            (logand (ash value pos) mask))))

(defun mask-field (bytespec integer)
  "Return INTEGER with only the BYTESPEC field retained."
  (let* ((size (byte-size bytespec))
         (pos  (byte-position bytespec))
         (mask (ash (1- (ash 1 size)) pos)))
    (logand integer mask)))

(defun deposit-field (value bytespec integer)
  "Like DPB but value is already a field (not raw value)."
  (let* ((size (byte-size bytespec))
         (pos  (byte-position bytespec))
         (mask (ash (1- (ash 1 size)) pos)))
    (logior (logandc2 integer mask)
            (logand value mask))))

(defun %set-ldb (bytespec integer new-value)
  "Setter helper for (setf (ldb bytespec place) val); returns new integer."
  (dpb new-value bytespec integer))

(defun %set-mask-field (bytespec integer new-value)
  "Setter helper for (setf (mask-field bytespec place) val); returns new integer."
  (deposit-field new-value bytespec integer))

;;; --- get-setf-expansion (CL public function) ---
;;; Defined here (not in cil-macros.lisp) to avoid SBCL package lock.
;;; Calls the compiler-internal %get-setf-expansion which is defined in cil-macros.lisp.
(defun get-setf-expansion (place &optional env)
  (let ((*get-setf-expansion-env* (list env)))
    (declare (special *get-setf-expansion-env*))
    (%get-setf-expansion place)))

;;; ===== Generic atomic operations on arbitrary CL places =====
;;;
;;; dotcl:compare-and-swap / atomic-incf / atomic-decf. A cons field named by a
;;; standard accessor (CAR, CDR, FIRST, REST, CADR and the other C[AD]R
;;; compositions, SECOND .. TENTH, NTH) is lock-free: the runtime swaps the cons's
;;; field with Interlocked.CompareExchange (%CAS-CAR and friends). Every other
;;; place is lock-based (a single global monitor): correct among concurrent
;;; atomic operations, but NOT lock-free. Because those expand through
;;; GET-SETF-EXPANSION, every place SETF understands works uniformly: a
;;; special/lexical variable, SVREF/AREF, GETHASH, SLOT-VALUE, a struct slot, etc.
;;; The place subforms are captured to temporaries up front, so the
;;; read-compare-write runs under the lock on a consistent snapshot. A cons field
;;; reached through a user-defined macro, setf function or setf expander goes
;;; through the lock, which does not exclude %CAS-CAR on the same field: swap such
;;; a field through one of the standard accessors. For a single 64-bit counter the lock-free
;;; MAKE-ATOMIC-LONG primitive is the faster path.
;;;
;;; The DOTCL-package macro names are interned and registered at runtime rather
;;; than written with dotcl:: reader syntax, because the SBCL cross-compile host
;;; that reads this file has no DOTCL package: the same reason
;;; without-package-locks is registered from C#. Helper functions and the lock
;;; special variable stay unqualified (internal); only the user-facing macro
;;; names need to live in DOTCL.
(defvar *cas-lock* (%make-lock "dotcl-cas-global"))

(defun %cas-special-variable-p (place)
  "True when PLACE is a symbol naming a globally special variable, which no
   lexical binding can shadow, so its value is the dynamic one wherever the
   form appears. Not a constant, and not a symbol macro."
  (and (symbolp place) place (not (eq place t))
       (not (keywordp place))
       (not (constantp place))
       (global-special-p place)))

(defun %cas-cons-field (place)
  "When PLACE is a standard accessor of one cons field -- CAR, CDR, FIRST, REST,
   the C[AD]{2,4}R compositions, SECOND .. TENTH, or NTH -- return :CAR or :CDR
   and a form for the cons that holds the field. Else NIL."
  (when (and (consp place) (symbolp (car place)) (consp (cdr place))
             (eq (symbol-package (car place)) (find-package "COMMON-LISP")))
    (let* ((op (car place)) (args (cdr place)) (name (symbol-name op)) (len (length name))
           (nth-index (position op '(first second third fourth fifth
                                     sixth seventh eighth ninth tenth))))
      (cond
        ((eq op 'nth)
         (when (and (consp (cdr args)) (null (cddr args)))
           (values :car `(nthcdr ,(car args) ,(cadr args)))))
        ((cdr args) nil)
        ((eql nth-index 0) (values :car (car args)))
        (nth-index (values :car `(nthcdr ,nth-index ,(car args))))
        ((eq op 'rest) (values :cdr (car args)))
        ((and (<= 3 len 6) (char= (char name 0) #\C) (char= (char name (1- len)) #\R)
              (every (lambda (ch) (or (char= ch #\A) (char= ch #\D)))
                     (subseq name 1 (1- len))))
         ;; (CADDR X) is the car of (CDR (CDR X)): the first letter names the
         ;; field, the rest walk to its cons, innermost last.
         (let ((form (car args)))
           (loop for i from (- len 2) downto 2
                 do (setq form (list (if (char= (char name i) #\A) 'car 'cdr) form)))
           (values (if (char= (char name 1) #\A) :car :cdr) form)))))))

(defun %cas-struct-field (place)
  "When PLACE is a call of a DEFSTRUCT slot accessor the compiler knows, return the form of the
   structure, the slot index and the structure name the accessor checks. Else NIL. The compiler's
   tables are looked up by name: this file is compiled as user code, outside the compiler's package."
  (let* ((pkg (find-package "DOTCL.CIL-COMPILER"))
         (ref-fn (and pkg (find-symbol "STRUCT-SLOT-REF" pkg)))
         (owner-fn (and pkg (find-symbol "STRUCT-SLOT-REF-OWNER" pkg))))
    (when (and ref-fn (fboundp ref-fn) owner-fn (fboundp owner-fn)
               (consp place) (symbolp (car place)) (not (eq (car place) '%struct-ref)))
      (let* ((ref (funcall ref-fn place))
             (owner-form (and ref (funcall owner-fn place)))
             (owner (and owner-form (symbolp owner-form) owner-form)))
        (when (and ref owner (integerp (cdr ref)))
          (values (car ref) (cdr ref) owner))))))

(defun %cas-lock-free-form (place old new)
  "A lock-free form for COMPARE-AND-SWAP of PLACE when it is a structure slot accessor or an SVREF, else NIL."
  (cond
    ((and (consp place) (eq (car place) 'svref) (consp (cdr place)) (consp (cddr place)) (null (cdddr place)))
     (let ((v (gensym "V")) (i (gensym "I")) (o (gensym "OLD")) (n (gensym "NEW")))
       `(let* ((,v ,(cadr place)) (,i ,(caddr place)) (,o ,old) (,n ,new)) (%cas-svref ,v ,i ,o ,n))))
    (t (multiple-value-bind (obj idx owner) (%cas-struct-field place)
         (when obj
           (let ((s (gensym "S")) (o (gensym "OLD")) (n (gensym "NEW")))
             `(let* ((,s ,obj) (,o ,old) (,n ,new))
                (unless (%struct-typep ,s ',owner) (error 'type-error :datum ,s :expected-type ',owner))
                (%cas-struct-slot ,s ,idx ,o ,n))))))))

(defun %atomic-delta-lock-free-form (place delta op)
  (cond
    ((and (consp place) (eq (car place) 'svref) (consp (cdr place)) (consp (cddr place)) (null (cdddr place)))
     (let ((v (gensym "V")) (i (gensym "I")) (d (gensym "D")))
       `(let* ((,v ,(cadr place)) (,i ,(caddr place)) (,d ,delta)) (%atomic-delta-svref ,v ,i ,d ,(eq op '-)))))
    (t (multiple-value-bind (obj idx owner) (%cas-struct-field place)
         (when obj
           (let ((s (gensym "S")) (d (gensym "D")))
             `(let* ((,s ,obj) (,d ,delta))
                (unless (%struct-typep ,s ',owner) (error 'type-error :datum ,s :expected-type ',owner))
                (%atomic-delta-struct-slot ,s ,idx ,d ,(eq op '-)))))))))

(defun %cas-expand (place old new)
  ;; Returns the PRIOR value of PLACE (sb-ext / CCL / Interlocked.CompareExchange
  ;; convention), not a T/NIL success flag: success is (eql old ret), and a failed CAS
  ;; hands back the current value for the next retry with no separate (racy) re-read.
  ;;
  ;; The comparison is EQL, not EQ. SBCL specifies EQ, but its fixnums are
  ;; immediates, so EQ there behaves as a value comparison for exactly the objects
  ;; EQL adds: numbers and characters. Here they are boxed and only a small cache
  ;; is shared, so EQ would make a CAS on a counter start failing the moment it
  ;; left that cache -- code ported from sb-ext works up to a point and then
  ;; silently stops swapping. EQL restores the intended semantics; it costs one
  ;; type test per attempt, under a lock that already dominates it.
  ;; A globally special variable is read and written by the runtime under the
  ;; same lock (%CAS-SYMBOL-VALUE), so the lock is held only for the read and the
  ;; write. Through the general expansion the lock is held while Lisp code runs,
  ;; and interpreted, that is long enough for the threads waiting on it to queue
  ;; up behind each other.
  (when (%cas-special-variable-p place)
    (return-from %cas-expand
      `(%cas-symbol-value *cas-lock* ',place ,old ,new)))
  ;; A cons field: the runtime swaps it without the lock, comparing by EQL.
  (multiple-value-bind (field cell) (%cas-cons-field place)
    (case field
      (:car (return-from %cas-expand `(%cas-car ,cell ,old ,new)))
      (:cdr (return-from %cas-expand `(%cas-cdr ,cell ,old ,new)))))
  (let ((lock-free (%cas-lock-free-form place old new)))
    (when lock-free (return-from %cas-expand lock-free)))
  (multiple-value-bind (temps vals stores setter getter) (get-setf-expansion place)
    (let ((s (car stores)) (o (gensym "OLD")) (n (gensym "NEW")) (cur (gensym "CUR")))
      `(let* (,@(mapcar #'list temps vals) (,o ,old) (,n ,new))
         (%acquire-lock *cas-lock* t)
         (unwind-protect
              (let ((,cur ,getter))
                (when (eql ,cur ,o) (let ((,s ,n)) ,setter))
                ,cur)
           (%release-lock *cas-lock*))))))

(defun %atomic-delta-expand (place delta op)
  ;; A globally special variable: the runtime does it under the lock, as in
  ;; %CAS-EXPAND.
  (when (%cas-special-variable-p place)
    (return-from %atomic-delta-expand
      `(%atomic-delta-symbol-value *cas-lock* ',place ,delta ,(eq op '-))))
  ;; A cons field: a CAS loop in the runtime, so it excludes %CAS-CAR / %CAS-CDR.
  (multiple-value-bind (field cell) (%cas-cons-field place)
    (case field
      (:car (return-from %atomic-delta-expand
              `(%atomic-delta-car ,cell ,delta ,(eq op '-))))
      (:cdr (return-from %atomic-delta-expand
              `(%atomic-delta-cdr ,cell ,delta ,(eq op '-))))))
  (let ((lock-free (%atomic-delta-lock-free-form place delta op)))
    (when lock-free (return-from %atomic-delta-expand lock-free)))
  (multiple-value-bind (temps vals stores setter getter) (get-setf-expansion place)
    (let ((s (car stores)) (d (gensym "D")) (r (gensym "NEW")))
      `(let* (,@(mapcar #'list temps vals) (,d ,delta))
         (%acquire-lock *cas-lock* t)
         (unwind-protect
              (let* ((,r (,op ,getter ,d)) (,s ,r)) ,setter ,r)
           (%release-lock *cas-lock*))))))

(let ((cas  (intern "COMPARE-AND-SWAP" "DOTCL"))
      (ainc (intern "ATOMIC-INCF" "DOTCL"))
      (adec (intern "ATOMIC-DECF" "DOTCL"))
      (pkg  (find-package "DOTCL")))
  (%register-macro-function-rt cas
    (lambda (form env) (declare (ignore env))
      (%cas-expand (cadr form) (caddr form) (cadddr form))))
  (%register-macro-function-rt ainc
    (lambda (form env) (declare (ignore env))
      (%atomic-delta-expand (cadr form) (if (cddr form) (caddr form) 1) '+)))
  (%register-macro-function-rt adec
    (lambda (form env) (declare (ignore env))
      (%atomic-delta-expand (cadr form) (if (cddr form) (caddr form) 1) '-)))
  (export (list cas ainc adec) pkg))

;;; WITHOUT-INTERRUPTS and friends, with SBCL's semantics: INTERRUPT-THREAD
;;; functions and Ctrl-C reaching a thread inside WITHOUT-INTERRUPTS wait
;;; until it leaves. ALLOW-WITH-INTERRUPTS and WITH-LOCAL-INTERRUPTS are only
;;; meaningful lexically inside WITHOUT-INTERRUPTS.
(defun %without-interrupts-expand (body enabled allow awi wli recv)
  (let ((outer (gensym "OUTER-ALLOW")) (fn (gensym "WITHOUT-INTERRUPTS-BODY")))
    `(let ((,outer ,allow))
       (flet ((,fn ()
                (let ((,enabled nil) (,allow nil))
                  (macrolet ((,awi (&body forms)
                               (list* 'let '((,allow ,outer)) forms))
                             (,wli (&body forms)
                               (list 'let* '((,allow ,outer) (,enabled ,outer))
                                     '(when ,outer (,recv))
                                     (cons 'locally forms))))
                    ,@body))))
         (if ,enabled
             (unwind-protect (,fn) (,recv))
             (,fn))))))

(defun %with-interrupts-expand (body enabled allow recv)
  (let ((allowp (gensym "ALLOWP")) (enablep (gensym "ENABLEP")))
    `(let* ((,allowp ,allow) (,enablep ,enabled) (,enabled (or ,enablep ,allowp)))
       (when (and ,allowp (not ,enablep)) (,recv))
       (locally ,@body))))

(let* ((pkg (find-package "DOTCL"))
       (wo (intern "WITHOUT-INTERRUPTS" pkg))
       (wi (intern "WITH-INTERRUPTS" pkg))
       (awi (intern "ALLOW-WITH-INTERRUPTS" pkg))
       (wli (intern "WITH-LOCAL-INTERRUPTS" pkg))
       (enabled (intern "*INTERRUPTS-ENABLED*" pkg))
       (allow (intern "*ALLOW-WITH-INTERRUPTS*" pkg))
       (recv (intern "%RECEIVE-PENDING-INTERRUPT" pkg)))
  (%register-macro-function-rt wo
    (lambda (form env) (declare (ignore env))
      (%without-interrupts-expand (cdr form) enabled allow awi wli recv)))
  (%register-macro-function-rt wi
    (lambda (form env) (declare (ignore env))
      (%with-interrupts-expand (cdr form) enabled allow recv)))
  (dolist (name (list awi wli))
    (let ((name name))
      (%register-macro-function-rt name
        (lambda (form env) (declare (ignore env))
          (error "~S is valid only inside ~S." (car form) wo)))))
  (export (list wo wi awi wli) pkg))

;;; --- Missing numeric functions ---

(defun signum (n)
  (cond
    ((complexp n)
     (if (zerop n) n
       (let ((a (abs n)))
         ;; Coerce abs to match the float type of the complex parts
         (cond
           ((typep (realpart n) 'single-float)
            (/ n (coerce a 'single-float)))
           ((typep (realpart n) 'double-float)
            (/ n a))
           ;; Integer/rational complex: result should be single-float complex
           (t (/ (complex (coerce (realpart n) 'single-float)
                          (coerce (imagpart n) 'single-float))
                 (coerce a 'single-float)))))))
    ((rationalp n) (cond ((plusp n) 1) ((minusp n) -1) (t 0)))
    ((typep n 'single-float) (cond ((plusp n) 1.0) ((minusp n) -1.0) (t n)))
    ((typep n 'double-float) (cond ((plusp n) 1.0d0) ((minusp n) -1.0d0) (t n)))
    (t (error 'type-error :datum n :expected-type 'number))))

;; SCALE-FLOAT is registered in the runtime (Runtime.Arithmetic.cs): it needs
;; scaleB so that the power of two is never built as a float of its own.

(defun %simplest-rational-between (lo hi)
  "The smallest-denominator rational R with LO <= R <= HI, given 0 < LO <= HI.
   Continued-fraction (Stern-Brocot) descent: the simplest rational in an interval
   is either the smallest integer it contains, or FLOOR(LO) + 1/(simplest rational
   in the reciprocal of the fractional interval)."
  (labels ((simplest (lo hi)
             (multiple-value-bind (fl rem) (floor lo)
               (cond
                 ((zerop rem) fl)                 ; LO is an integer; simplest possible
                 ((< fl (floor hi)) (1+ fl))      ; integer FL+1 lies in (LO, HI]
                 (t (+ fl (/ (simplest (/ (- hi fl)) (/ (- lo fl))))))))))
    (simplest lo hi)))

(defun %simplest-between-int (ln ld hn hd)
  "The smallest-denominator rational N/D with LN/LD <= N/D <= HN/HD, given 0 < LN/LD <= HN/HD, as the values N and D.
   The same descent as %SIMPLEST-RATIONAL-BETWEEN, on integer numerators and denominators: no ratio is built or
   reduced on the way, and the result is in lowest terms by construction."
  (multiple-value-bind (fl rem) (floor ln ld)
    (cond
      ((zerop rem) (values fl 1))
      ((< fl (floor hn hd)) (values (1+ fl) 1))
      (t (multiple-value-bind (n d) (%simplest-between-int hd (- hn (* fl hd)) ld (- ln (* fl ld)))
           (values (+ (* fl n) d) n))))))

(defun rationalize (x)
  "Return the SIMPLEST rational that rounds to X (CLHS): the smallest-denominator
   rational within X's rounding interval; not RATIONAL's exact fraction. E.g.
   (rationalize 3.2d0) => 16/5, (rationalize 0.1d0) => 1/10."
  (cond
    ((rationalp x) x)
    ((floatp x)
     (if (zerop x)
         0
         (multiple-value-bind (m e s) (integer-decode-float x)
          (if (>= e 0)
           ;; An integer-valued float is its own simplest rational.
           (if (minusp s) (- (ash m e)) (ash m e))
           ;; X's magnitude is M*2^E; the rounding interval is a half-ulp (2^(E-1))
           ;; on each side. Find the simplest rational in it, then re-apply the sign.
           ;; Everything below is exact integer arithmetic over the common denominator 2^(2-E): the
           ;; value is M/2^-E, the upper rounding boundary is half an ulp above it, the lower one half an ulp
           ;; below it (a quarter ulp when X sits on a power-of-2 mantissa boundary, since the float just
           ;; below has half the spacing; below the smallest normal number the spacing no longer shrinks, so a
           ;; subnormal (or the smallest normal) has a neighbour as far below as above).
           (let* ((min-e (if (typep x 'double-float) -1074 -149))
                  (den (ash 1 (- 2 e)))
                  (lo-n (- (* 4 m) (if (and (= m (ash 1 (1- (float-digits x)))) (> e min-e)) 1 2)))
                  (hi-n (+ (* 4 m) 2))
                  (cand (multiple-value-bind (n d) (%simplest-between-int lo-n den hi-n den)
                          (/ n d)))
                  (r (if (minusp s) (- cand) cand)))
             ;; The result must round back to X (CLHS). The interval is closed here, but
             ;; a boundary that rounds to even lands on the neighbour instead: look again
             ;; strictly inside it. If that does not work either, the exact rational (which
             ;; always rounds to X) is the answer.
             (if (= (float r x) x)
                 r
                 (let* ((lo (/ lo-n den))
                        (hi (/ hi-n den))
                        (d (/ (- hi lo) (ash 1 100)))
                        (cand2 (%simplest-rational-between (+ lo d) (- hi d)))
                        (r2 (if (minusp s) (- cand2) cand2)))
                   (if (= (float r2 x) x) r2 (rational x)))))))))
    (t (rational x))))

(defun conjugate (z)
  (unless (numberp z) (error 'type-error :datum z :expected-type 'number))
  (if (complexp z)
      (complex (realpart z) (- (imagpart z)))
      z))

;;; ===== DOCUMENTATION generic function (CLHS) =====

;; Global storage: (cons object doc-type) -> string
(defvar *%pprint-level* 0)

(defvar *compilation-unit-depth* 0)
(defvar *deferred-compilation-warnings* nil)

(defvar *documentation-table* (make-hash-table :test #'equal :synchronized t))

;; Function object -> docstring. The one place a function's docstring lives:
;; DEFUN and DEFGENERIC reach it through (SETF DOCUMENTATION) on the name, a
;; caller holding the object (#'f) sets it directly, and the name reader asks
;; it before the name's own entry, so both spellings see the same docstring.
;; Weak on the key so that a redefinition does not keep the old function alive
;; just for its docstring.
(defvar *function-object-documentation*
  (make-hash-table :test 'eq :weakness :key :synchronized t))

;; Helper to make a key for the documentation table
(defun %doc-key (obj doc-type)
  (cons obj doc-type))

;; Documentation of an object that has an identity of its own (a method, a
;; generic function, a package ...) rather than a name: object -> alist of
;; (doc-type . docstring). Weak on the object, like the table above for functions,
;; so that a method a reload replaced is not kept alive (with the code of the old
;; load) by the docstring it carried. Names (symbols, lists), strings and numbers
;; keep using the EQUAL table, which has to compare them by value.
(defvar *object-documentation*
  (make-hash-table :test 'eq :weakness :key :synchronized t))

(defun %documented-by-identity-p (x)
  (not (or (symbolp x) (consp x) (stringp x) (numberp x) (characterp x))))

(defun %object-doc (x doc-type)
  (values (cdr (assoc doc-type (gethash x *object-documentation*) :test #'equal))))

(defun %set-object-doc (x doc-type new-value)
  (let* ((entries (gethash x *object-documentation*))
         (rest (remove doc-type entries :key #'car :test #'equal)))
    (if new-value
        (setf (gethash x *object-documentation*) (acons doc-type new-value rest))
        (if rest
            (setf (gethash x *object-documentation*) rest)
            (remhash x *object-documentation*))))
  new-value)

;; Helper to get documentation (returns single value, not gethash's two values)
(defun %get-doc (obj doc-type)
  ;; A slot definition carries its own documentation. AMOP passes it to
  ;; EFFECTIVE-SLOT-DEFINITION-CLASS, and an effective slot definition is built
  ;; rather than defined, so nothing ever registered it in the table below.
  ;; %SLOT-DEF-DOCUMENTATION-OR-NIL answers NIL for everything else, which keeps
  ;; this file free of a reference to the MOP package -- it is read by the host
  ;; Lisp during the cross compile, where that package does not exist.
  (or (%slot-def-documentation-or-nil obj)
      (if (%documented-by-identity-p obj)
          (%object-doc obj doc-type)
          (values (gethash (%doc-key obj doc-type) *documentation-table*)))))

;; Docstrings for the external functions, macros, special operators and
;; variables of the COMMON-LISP package. The text lives in one data file,
;; compiler/cl-docstrings.lisp, which is the only thing that sets
;; *CL-BUILTIN-DOCSTRINGS*: a build that leaves that file out gets NIL here and
;; every lookup below simply answers NIL.
;;
;; That file sets it to a function of no arguments returning a list of
;; (KIND (SYMBOL-NAME DOCSTRING) ...) groups. The list is a literal inside the
;; function's body, so loading the core only defines the function; the list is
;; built, and turned into per-kind EQ tables, on the first lookup. An image
;; that never asks for documentation never pays for any of it.
(defvar *cl-builtin-docstrings* nil)
(defvar *cl-builtin-doc-tables* nil)

(defun %cl-builtin-doc-tables ()
  (or *cl-builtin-doc-tables*
      (let ((cl (find-package "COMMON-LISP"))
            (tables '()))
        (dolist (group (funcall *cl-builtin-docstrings*))
          (let ((table (make-hash-table :test 'eq)))
            (dolist (entry (cdr group))
              (multiple-value-bind (sym status) (find-symbol (car entry) cl)
                (when (eq status :external)
                  (setf (gethash sym table) (cadr entry)))))
            (push (cons (car group) table) tables)))
        ;; Threads that race here each build the same tables; whichever store
        ;; lands last is as good as the other.
        (setq *cl-builtin-doc-tables* tables))))

;; The built-in docstring of KIND ("function" or "variable") for SYMBOL, or NIL.
;; Only external symbols of the COMMON-LISP package have one.
(defun %cl-builtin-documentation (symbol kind)
  (when (and (symbolp symbol)
             *cl-builtin-docstrings*
             (eq (symbol-package symbol) (find-package "COMMON-LISP")))
    (let ((table (cdr (assoc kind (%cl-builtin-doc-tables) :test #'string=))))
      (and table (values (gethash symbol table))))))

;; Lambda lists for the operators of the COMMON-LISP package, set only by
;; compiler/cl-lambda-lists.lisp in the same way as the docstrings above, and
;; for those of the DOTCL, DOTNET, DOTCL-MOP and DOTCL-CLTL2 packages, set only
;; by compiler/ext-lambda-lists.lisp as ((package-name entry ...) ...).
;; DOTCL:FUNCTION-LAMBDA-LIST asks %CL-BUILTIN-LAMBDA-LIST first.
(defvar *cl-builtin-lambda-lists* nil)
(defvar *ext-builtin-lambda-lists* nil)
(defvar *cl-builtin-lambda-list-tables* nil)

;; "A (B &KEY C)" -> (A (B &KEY C)). A name that is an external symbol of
;; COMMON-LISP is that symbol; any other name is a fresh uninterned symbol, so
;; reading the table interns nothing.
(defun %parse-builtin-lambda-list (text)
  (let ((cl (find-package "COMMON-LISP"))
        (stack (list nil))
        (i 0)
        (n (length text)))
    (loop while (< i n)
          do (let ((c (char text i)))
               (cond ((char= c #\Space) (incf i))
                     ((char= c #\() (push nil stack) (incf i))
                     ((char= c #\))
                      (let ((inner (nreverse (pop stack))))
                        (push inner (car stack)))
                      (incf i))
                     (t
                      (let* ((end (or (position-if (lambda (ch) (member ch '(#\Space #\( #\))))
                                                   text :start i)
                                      n))
                             (name (subseq text i end)))
                        (multiple-value-bind (sym status) (find-symbol name cl)
                          (push (if (eq status :external) sym (make-symbol name))
                                (car stack)))
                        (setq i end))))))
    (nreverse (car stack))))

;; (symbol -> lambda list . function object -> symbol), built on first use.
;; A function object two names share answers as the first of them, so the
;; COMMON-LISP entries come first.
(defun %cl-builtin-lambda-list-tables ()
  (or *cl-builtin-lambda-list-tables*
      (let ((by-symbol (make-hash-table :test 'eq))
            (by-function (make-hash-table :test 'eq)))
        (dolist (section (cons (cons "COMMON-LISP" (funcall *cl-builtin-lambda-lists*))
                               (and *ext-builtin-lambda-lists*
                                    (funcall *ext-builtin-lambda-lists*))))
          (let ((pkg (find-package (car section))))
            (when pkg
              (dolist (entry (cdr section))
                (multiple-value-bind (sym status) (find-symbol (car entry) pkg)
                  (when (and (eq status :external) (eq (symbol-package sym) pkg))
                    (setf (gethash sym by-symbol) (%parse-builtin-lambda-list (cadr entry)))
                    (when (and (fboundp sym) (not (special-operator-p sym)))
                      (let ((fn (or (macro-function sym) (fdefinition sym))))
                        (unless (gethash fn by-function)
                          (setf (gethash fn by-function) sym))))))))))
        (setq *cl-builtin-lambda-list-tables* (cons by-symbol by-function)))))

;; The table's lambda list for a fbound external CL symbol, or for the function
;; or macro function one names, as a one-element list; NIL when it has none.
(defun %cl-builtin-lambda-list (fn-or-name)
  (when *cl-builtin-lambda-lists*
    (let* ((tables (%cl-builtin-lambda-list-tables))
           (sym (if (symbolp fn-or-name)
                    (and (fboundp fn-or-name) fn-or-name)
                    (values (gethash fn-or-name (cdr tables))))))
      (when sym
        (multiple-value-bind (ll found) (gethash sym (car tables))
          (and found (list ll)))))))

;; --- DOCUMENTATION methods ---

(defgeneric documentation (x doc-type))

;; Default: return NIL
(defmethod documentation ((x t) (doc-type t))
  (%get-doc x doc-type))

;; The function a function NAME denotes, when that function can carry a
;; docstring: a macro's expander for a macro, NIL for an unbound name, a special
;; operator, or a list that is not a (SETF symbol) name. A traced name answers
;; for the function TRACE wrapped, as on SBCL.
(defun %documented-function-of (name)
  (cond ((consp name)
         (when (and (eq (car name) 'setf) (consp (cdr name))
                    (symbolp (cadr name)) (null (cddr name))
                    (fboundp name))
           (%untraced-function (fdefinition name))))
        ((not (symbolp name)) nil)
        ((special-operator-p name) nil)
        ((macro-function name))
        ((fboundp name) (%untraced-function (fdefinition name)))))

;; (documentation <name> 'function). The docstring belongs to the function the
;; name denotes (SBCL keeps one docstring per function), so that is asked first.
;; An entry that is present with NIL means "cleared". The name's own entry only
;; holds a docstring set while the name was unbound (SBCL keeps that one across
;; a later DEFUN too): a docstring set on a bound name goes to the function
;; alone, so a redefinition without one answers NIL, not the old definition's.
;; Built-in docs come last.
(defun %name-function-documentation (name)
  (let ((fn (%documented-function-of name)))
    (multiple-value-bind (doc present)
        (if fn (gethash fn *function-object-documentation*) (values nil nil))
      (if present
          doc
          (or (%get-doc name 'function)
              (%cl-builtin-documentation name "function")
              (and (symbolp name) (%get-function-documentation name)))))))

;; (documentation <function> 't): function object documentation
(defmethod documentation ((x function) (doc-type (eql t)))
  (values (gethash x *function-object-documentation*)))

;; (documentation <function> 'function)
(defmethod documentation ((x function) (doc-type (eql 'function)))
  (documentation x t))

;; (documentation <symbol> 'function): user-set docs first, then built-in docs
;; registered via [LispDoc]/SetFunctionDoc (mirrors the variable path) (#25).
(defmethod documentation ((x symbol) (doc-type (eql 'function)))
  (%name-function-documentation x))

;; (documentation <symbol> 'variable). A docstring set with (SETF DOCUMENTATION)
;; and one given by DEFVAR, DEFPARAMETER or DEFCONSTANT share one store in the
;; runtime, keyed by the symbol, where the later of the two wins. Built-in docs
;; come last.
(defmethod documentation ((x symbol) (doc-type (eql 'variable)))
  (or (%get-variable-documentation x)
      (%cl-builtin-documentation x "variable")))

;; (documentation <symbol> 'type)
(defmethod documentation ((x symbol) (doc-type (eql 'type)))
  (%get-doc x 'type))

;; (documentation <symbol> 'structure)
(defmethod documentation ((x symbol) (doc-type (eql 'structure)))
  (%get-doc x 'structure))

;; (documentation <symbol> 'compiler-macro)
(defmethod documentation ((x symbol) (doc-type (eql 'compiler-macro)))
  (%get-doc x 'compiler-macro))

;; (documentation <symbol> 'setf)
(defmethod documentation ((x symbol) (doc-type (eql 'setf)))
  (%get-doc x 'setf))

;; (documentation <list> 'function): for (setf foo)
(defmethod documentation ((x list) (doc-type (eql 'function)))
  (%name-function-documentation x))

;; (documentation <list> 'compiler-macro)
(defmethod documentation ((x list) (doc-type (eql 'compiler-macro)))
  (%get-doc x 'compiler-macro))

;; (documentation <package> 't)
(defmethod documentation ((x package) (doc-type (eql t)))
  (%get-doc x t))

;; Reader and writer methods for a direct slot that reached a class through the
;; metaobject protocol: a metaclass's INITIALIZE-INSTANCE that added or rewrote
;; :DIRECT-SLOTS, ENSURE-CLASS, or REINITIALIZE-INSTANCE of the class. AMOP has
;; class initialization define these; DEFCLASS defines the ones it knows about in
;; its own expansion, and the runtime calls this for the rest once the class is
;; registered under CLASS-NAME. The methods are the ones that expansion makes.
(defun %define-slot-accessors (class-name slot-name readers writers)
  (dolist (r readers)
    (eval `(defmethod ,r ((object ,class-name)) (slot-value object ',slot-name)))
    (%register-accessor-method (fdefinition r) (find-class class-name) slot-name))
  (dolist (w writers)
    (eval `(defmethod ,w ((new-value t) (object ,class-name))
             (setf (slot-value object ',slot-name) new-value)))
    (%register-accessor-method (fdefinition w) (find-class class-name) slot-name))
  nil)

;; (documentation <class> 'type) and (documentation <class> t).
;;
;; DEFCLASS files its docstring under the class NAME, which is what
;; (documentation 'foo 'type) reads. A caller holding the class OBJECT -- what
;; FIND-CLASS and CLASS-OF hand back, and the only thing a metaobject walker
;; has -- fell through to the default T/T method, which looked the object
;; itself up in the table and found nothing.
;;
;; The object is consulted first so that a (SETF DOCUMENTATION) applied to the
;; class object is what comes back; the name is the fallback, which is where
;; DEFCLASS put it. An anonymous class has no name and stops at the first.
(defmethod documentation ((x class) (doc-type (eql 'type)))
  (or (%get-doc x 'type)
      (let ((name (class-name x)))
        (and name (%get-doc name 'type)))))

(defmethod documentation ((x class) (doc-type (eql t)))
  (documentation x 'type))

;; --- (SETF DOCUMENTATION) methods ---

(defgeneric (setf documentation) (new-value x doc-type))

;; A class object's documentation is the one of the type its name denotes
;; (DEFCLASS puts it there), so (SETF DOCUMENTATION) on the object and on the name
;; are the same store, read back by either. An anonymous class keeps its own.
(defun %set-class-documentation (new-value x)
  (let ((key (or (class-name x) x)))
    (if (%documented-by-identity-p key)
        (%set-object-doc key 'type new-value)
        (if new-value
            (setf (gethash (%doc-key key 'type) *documentation-table*) new-value)
            (remhash (%doc-key key 'type) *documentation-table*))))
  new-value)

(defmethod (setf documentation) ((new-value t) (x class) (doc-type (eql 'type)))
  (%set-class-documentation new-value x))

(defmethod (setf documentation) ((new-value t) (x class) (doc-type (eql t)))
  (%set-class-documentation new-value x))

;; Default setter
(defmethod (setf documentation) ((new-value t) (x t) (doc-type t))
  (if (%documented-by-identity-p x)
      (%set-object-doc x doc-type new-value)
      (if new-value
          (setf (gethash (%doc-key x doc-type) *documentation-table*) new-value)
          (remhash (%doc-key x doc-type) *documentation-table*)))
  new-value)

;; (setf (documentation <function> 't) val)
;;
;; A NIL is stored rather than removed: the entry, present with NIL, is what
;; tells the name reader above that the docstring was cleared, so a name that
;; denotes this function answers NIL as well.
(defmethod (setf documentation) ((new-value t) (x function) (doc-type (eql t)))
  (setf (gethash x *function-object-documentation*) new-value)
  new-value)

;; (setf (documentation <function> 'function) val)
(defmethod (setf documentation) ((new-value t) (x function) (doc-type (eql 'function)))
  (setf (documentation x t) new-value))

;; (setf (documentation <symbol> 'function) val)
;;
;; A bound name's docstring goes onto the function (or macro expander) it
;; currently denotes, and only there, so that it goes away with that definition,
;; as in SBCL; any entry the name held from while it was unbound is dropped. An
;; unbound name, or a special operator, keeps it under the name. DEFUN, DEFMACRO
;; and DEFGENERIC store their docstring through here after the definition is
;; installed.
(defun %set-name-function-documentation (new-value name)
  (let ((fn (%documented-function-of name)))
    (cond (fn
           (setf (gethash fn *function-object-documentation*) new-value)
           (remhash (%doc-key name 'function) *documentation-table*))
          (new-value
           (setf (gethash (%doc-key name 'function) *documentation-table*) new-value))
          (t (remhash (%doc-key name 'function) *documentation-table*))))
  new-value)

(defmethod (setf documentation) ((new-value t) (x symbol) (doc-type (eql 'function)))
  (%set-name-function-documentation new-value x))

;; (setf (documentation <symbol> 'variable) val): the store DEFVAR writes, so
;; that NIL clears a docstring DEFVAR gave as well.
(defmethod (setf documentation) ((new-value t) (x symbol) (doc-type (eql 'variable)))
  (%set-variable-documentation x new-value)
  new-value)

;; (setf (documentation <symbol> 'type) val)
(defmethod (setf documentation) ((new-value t) (x symbol) (doc-type (eql 'type)))
  (if new-value
      (setf (gethash (%doc-key x 'type) *documentation-table*) new-value)
      (remhash (%doc-key x 'type) *documentation-table*))
  new-value)

;; (setf (documentation <symbol> 'structure) val)
(defmethod (setf documentation) ((new-value t) (x symbol) (doc-type (eql 'structure)))
  (if new-value
      (setf (gethash (%doc-key x 'structure) *documentation-table*) new-value)
      (remhash (%doc-key x 'structure) *documentation-table*))
  new-value)

;; (setf (documentation <symbol> 'compiler-macro) val)
(defmethod (setf documentation) ((new-value t) (x symbol) (doc-type (eql 'compiler-macro)))
  (if new-value
      (setf (gethash (%doc-key x 'compiler-macro) *documentation-table*) new-value)
      (remhash (%doc-key x 'compiler-macro) *documentation-table*))
  new-value)

;; (setf (documentation <symbol> 'setf) val)
(defmethod (setf documentation) ((new-value t) (x symbol) (doc-type (eql 'setf)))
  (if new-value
      (setf (gethash (%doc-key x 'setf) *documentation-table*) new-value)
      (remhash (%doc-key x 'setf) *documentation-table*))
  new-value)

;; (setf (documentation <list> 'function) val)
(defmethod (setf documentation) ((new-value t) (x list) (doc-type (eql 'function)))
  (%set-name-function-documentation new-value x))

;; (setf (documentation <list> 'compiler-macro) val)
(defmethod (setf documentation) ((new-value t) (x list) (doc-type (eql 'compiler-macro)))
  (if new-value
      (setf (gethash (%doc-key x 'compiler-macro) *documentation-table*) new-value)
      (remhash (%doc-key x 'compiler-macro) *documentation-table*))
  new-value)

;; (setf (documentation <package> 't) val)
(defmethod (setf documentation) ((new-value t) (x package) (doc-type (eql t)))
  (%set-object-doc x t new-value)
  new-value)

;; (documentation <symbol> 't): check function, then variable
(defmethod documentation ((x symbol) (doc-type (eql t)))
  (%get-doc x t))

;; Install docstrings for the DOTNET: built-in functions (#25). The C# registration
;; collects (symbol . docstring) pairs; apply them now that DOCUMENTATION is defined.
(dolist (%dn-doc (%dotnet-doc-alist))
  (setf (documentation (car %dn-doc) 'function) (cdr %dn-doc)))

;;; --- DESCRIBE-OBJECT: the default method ---
;;;
;;; One method on T that dispatches inside, rather than one method per type, so
;;; that a user who defines DESCRIBE-OBJECT on T replaces all of it and a user
;;; who defines it on a class of their own is more specific than every part of
;;; it. The kinds of information follow what SBCL prints: for a symbol, what it
;;; names as a function, a variable and a class; for a function, its lambda list
;;; and documentation; for an instance, its slots.
;;;
;;; Each section is protected on its own. DESCRIBE is a development tool, and a
;;; section that cannot be computed for some object must not take the ones that
;;; could with it.
;;;
;;; The MOP and DOTCL functions are looked up by name when called: this file is
;;; read by the host Lisp during the cross compile, where those packages do not
;;; exist.

(defun %describe-fn (name package)
  (let ((sym (find-symbol name package)))
    (and sym (fboundp sym) (symbol-function sym))))

(defun %describe-call (name package &rest args)
  "Call PACKAGE::NAME on ARGS, or answer NIL if it does not exist or fails."
  (let ((fn (%describe-fn name package)))
    (and fn (ignore-errors (apply fn args)))))

(defmacro %describe-section (&body body)
  `(handler-case (progn ,@body)
     (error () nil)))

(defun %describe-type-name (object)
  (string-downcase
   (princ-to-string
    (typecase object
      (fixnum 'fixnum)
      (integer 'bignum)
      (null 'null)
      (symbol 'symbol)
      (cons 'list)
      (generic-function 'generic-function)
      (compiled-function 'compiled-function)
      (function 'function)
      (condition 'condition)
      (class (class-name (class-of object)))
      (structure-object 'structure-object)
      (standard-object 'standard-object)
      (t (let ((type (type-of object)))
           (if (consp type) (car type) type)))))))

(defun %describe-value-string (value)
  "VALUE printed the way a describe line shows it: readably marked, and cut
short when it is long or deep."
  ;; The declarations here and below are redundant: the cross compiler knows
  ;; the standard special variables. They are harmless and were kept.
  (let ((*print-length* (or *print-length* 20))
        (*print-level* (or *print-level* 4)))
    (declare (special *print-length* *print-level*))
    (prin1-to-string value)))

(defun %describe-doc (stream text indent)
  (when (stringp text)
    (format stream "~&~ADocumentation:~%" indent)
    (with-input-from-string (in text)
      (loop for line = (read-line in nil nil)
            while line
            do (format stream "~A~A~%" (concatenate 'string indent "  ") line)))))

(defun %describe-lambda-list (stream fn-or-name indent)
  (multiple-value-bind (lambda-list foundp)
      (%describe-call "FUNCTION-LAMBDA-LIST" "DOTCL" fn-or-name)
    (when foundp
      (let ((*print-gensym* nil))
        (declare (special *print-gensym*))
        (format stream "~&~ALambda-list: ~A~%" indent
                (%describe-value-string lambda-list))))))

(defun %describe-source-file (stream fn-or-name indent)
  "The file a function was defined in, when dotcl recorded one."
  (let ((location (ignore-errors
                   (if (functionp fn-or-name)
                       (%describe-call "DEFINITION-SOURCE" "DOTCL" fn-or-name)
                       (%describe-call "FUNCTION-SOURCE-LOCATION" "DOTCL" fn-or-name)))))
    (when (and (consp location) (getf location :file))
      (format stream "~&~ASource file: ~A~%" indent (getf location :file)))))

(defun %describe-specializer (specializer)
  (cond ((typep specializer 'class) (class-name specializer))
        ((%describe-call "EQL-SPECIALIZER-OBJECT" "DOTCL-MOP" specializer)
         (list 'eql (%describe-call "EQL-SPECIALIZER-OBJECT" "DOTCL-MOP"
                                    specializer)))
        (t specializer)))

(defun %describe-methods (stream gf indent)
  (let ((methods (%describe-call "GENERIC-FUNCTION-METHODS" "DOTCL-MOP" gf)))
    (when methods
      (format stream "~&~AMethods:~%" indent)
      (dolist (m methods)
        (let ((qualifiers (ignore-errors (method-qualifiers m)))
              (specializers
                (mapcar #'%describe-specializer
                        (%describe-call "METHOD-SPECIALIZERS" "DOTCL-MOP" m))))
          (format stream "~A~{~S ~}~A~%" (concatenate 'string indent "  ") qualifiers
                  (%describe-value-string specializers)))))))

(defun %describe-function-body (stream fn indent)
  "Lambda list, documentation and, for a generic function, its methods."
  (%describe-section (%describe-lambda-list stream fn indent))
  (%describe-section (%describe-source-file stream fn indent))
  (%describe-section (%describe-doc stream (documentation fn t) indent))
  (when (typep fn 'generic-function)
    (%describe-section (%describe-methods stream fn indent))))

(defun %describe-slot-names (slots)
  (mapcar (lambda (s) (%describe-call "SLOT-DEFINITION-NAME" "DOTCL-MOP" s))
          slots))

(defun %describe-slots (stream object)
  (let ((slots (%describe-call "CLASS-SLOTS" "DOTCL-MOP" (class-of object))))
    (when slots
      (format stream "~&Slots:~%")
      (dolist (s slots)
        (let* ((name (%describe-call "SLOT-DEFINITION-NAME" "DOTCL-MOP" s))
               (allocation (%describe-call "SLOT-DEFINITION-ALLOCATION"
                                           "DOTCL-MOP" s)))
          (format stream "  ~30A = ~A~@[  (~(~S~) allocation)~]~%"
                  (princ-to-string name)
                  (handler-case
                      (if (slot-boundp object name)
                          (%describe-value-string (slot-value object name))
                          "#<unbound slot>")
                    (error () "#<unreadable slot>"))
                  (and allocation (not (eq allocation :instance))
                       allocation)))))))

(defun %describe-class (stream class indent)
  (%describe-section
    (%describe-doc stream (documentation class t) indent))
  (%describe-section
    (let ((cpl (%describe-call "CLASS-PRECEDENCE-LIST" "DOTCL-MOP" class)))
      (when cpl
        (format stream "~&~AClass precedence-list: ~{~S~^, ~}~%" indent
                (mapcar #'class-name cpl)))))
  (%describe-section
    (format stream "~&~ADirect superclasses: ~{~S~^, ~}~%" indent
            (mapcar #'class-name
                    (%describe-call "CLASS-DIRECT-SUPERCLASSES" "DOTCL-MOP"
                                    class))))
  (%describe-section
    (let ((subs (%describe-call "CLASS-DIRECT-SUBCLASSES" "DOTCL-MOP" class)))
      (if subs
          (format stream "~&~ADirect subclasses: ~{~S~^, ~}~%" indent
                  (mapcar #'class-name subs))
          (format stream "~&~ANo subclasses.~%" indent))))
  (%describe-section
    (let ((names (%describe-slot-names
                  (%describe-call "CLASS-DIRECT-SLOTS" "DOTCL-MOP" class))))
      (if names
          (format stream "~&~ADirect slots: ~{~S~^, ~}~%" indent names)
          (format stream "~&~ANo direct slots.~%" indent)))))

(defun %describe-symbol (stream sym)
  ;; As a function, macro or special operator.
  (%describe-section
    (when (fboundp sym)
      (let ((macro (macro-function sym))
            (fn (unless (special-operator-p sym) (symbol-function sym))))
        (format stream "~&~%~A names ~A:~%" sym
                (cond ((special-operator-p sym) "a special operator")
                      (macro "a macro")
                      ((typep fn 'generic-function) "a generic function")
                      (t "a compiled function")))
        (%describe-section (%describe-lambda-list stream sym "  "))
        (%describe-section (%describe-source-file stream sym "  "))
        (%describe-section
          (%describe-doc stream (documentation sym 'function) "  "))
        (when (typep fn 'generic-function)
          (%describe-section (%describe-methods stream fn "  "))))))
  ;; As a setf function.
  (%describe-section
    (let ((setf-name (list 'setf sym)))
      (when (fboundp setf-name)
        (let ((fn (fdefinition setf-name)))
          (format stream "~&~%~S names a ~:[compiled~;generic~] function:~%"
                  setf-name (typep fn 'generic-function))
          (%describe-function-body stream fn "  ")))))
  ;; As a variable.
  (%describe-section
    (let ((constant (and (constantp sym) (boundp sym)))
          (special (%symbol-special-p sym)))
      (when (or constant special (boundp sym))
        (format stream "~&~%~A names ~A:~%" sym
                (cond (constant "a constant variable")
                      (special "a special variable")
                      (t "an undeclared variable")))
        (format stream "~&  Value: ~A~%"
                (if (boundp sym)
                    (%describe-value-string (symbol-value sym))
                    "unbound"))
        (%describe-section
          (%describe-doc stream (documentation sym 'variable) "  ")))))
  ;; As a class.
  (%describe-section
    (let ((class (find-class sym nil)))
      (when class
        (format stream "~&~%~A names the ~(~A~) ~S:~%" sym
                (class-name (class-of class)) (class-name class))
        (%describe-class stream class "  "))))
  ;; Its property list.
  (%describe-section
    (when (symbol-plist sym)
      (format stream "~&~%Symbol-plist:~%")
      (loop for (key value) on (symbol-plist sym) by #'cddr
            do (format stream "  ~S -> ~A~%" key
                       (%describe-value-string value))))))

(defun %describe-list (stream list)
  ;; Walked by hand: LIST-LENGTH signals on a dotted list, and a circular one
  ;; must stop.
  (let ((length 0) (slow list) (fast list))
    (loop
      (cond ((null fast)
             (return (format stream "~&Length: ~D~%" length)))
            ((atom fast)
             (return (format stream "~&A dotted list with ~D element~:P.~%"
                             length length))))
      (setf fast (cdr fast))
      (incf length)
      (when (evenp length)
        (setf slow (cdr slow))
        (when (eq fast slow)
          (return (format stream "~&A circular list.~%")))))))

(defun %describe-array (stream array)
  (format stream "~&Element-type: ~S~%" (array-element-type array))
  (if (vectorp array)
      (format stream "~&Length: ~D~%" (length array))
      (format stream "~&Dimensions: ~S~%" (array-dimensions array)))
  (when (array-has-fill-pointer-p array)
    (format stream "~&Fill-pointer: ~D~%" (fill-pointer array)))
  (when (adjustable-array-p array)
    (format stream "~&Adjustable.~%")))

(defun %describe-hash-table (stream table)
  (format stream "~&Test: ~S~%" (hash-table-test table))
  (format stream "~&Count: ~D~%" (hash-table-count table))
  (format stream "~&Size: ~D~%" (hash-table-size table))
  (format stream "~&Rehash-size: ~S~%" (hash-table-rehash-size table))
  (format stream "~&Rehash-threshold: ~S~%" (hash-table-rehash-threshold table)))

(defun %describe-package (stream package)
  (%describe-section (%describe-doc stream (documentation package t) ""))
  (let ((nicknames (package-nicknames package))
        (uses (mapcar #'package-name (package-use-list package)))
        (used-by (mapcar #'package-name (package-used-by-list package)))
        (external 0))
    (do-external-symbols (s package) (declare (ignore s)) (incf external))
    (when nicknames (format stream "~&Nicknames: ~{~A~^, ~}~%" nicknames))
    (when uses (format stream "~&Use-list: ~{~A~^, ~}~%" uses))
    (when used-by (format stream "~&Used-by-list: ~{~A~^, ~}~%" used-by))
    (format stream "~&~D external symbol~:P.~%" external external)))

(defun %describe-header (object)
  "The first line of a description: the object itself. A symbol is written with
its package, which is the one thing about it the name alone does not say."
  (if (symbolp object)
      (let ((*package* (find-package "KEYWORD")))
        (declare (special *package*))
        (prin1-to-string object))
      (prin1-to-string object)))

(defmethod describe-object ((object t) stream)
  (format stream "~&~A~%  [~A]~%"
          (%describe-header object)
          (%describe-type-name object))
  (%describe-section
    (typecase object
      (symbol (%describe-symbol stream object))
      (function (terpri stream) (%describe-function-body stream object ""))
      (class (terpri stream) (%describe-class stream object ""))
      ((or structure-object standard-object condition)
       (terpri stream) (%describe-slots stream object))
      (character
       (format stream "~&~%Char-code: ~D~%" (char-code object))
       (let ((name (char-name object)))
         (when name (format stream "~&Char-name: ~A~%" name))))
      (cons (terpri stream) (%describe-list stream object))
      (array (terpri stream) (%describe-array stream object))
      (hash-table (terpri stream) (%describe-hash-table stream object))
      (package (terpri stream) (%describe-package stream object))))
  (values))

;;; --- ensure-generic-function ---
(defun %ensure-gf-required-params (ll)
  "The required parameter names of lambda-list LL (before any lambda-list keyword)."
  (let ((result nil))
    (dolist (x ll (nreverse result))
      (when (member x '(&rest &optional &key &allow-other-keys &body &aux))
        (return (nreverse result)))
      (push x result))))

(defun %ensure-gf-apply-lambda-list (gf lambda-list apo-params)
  "Apply LAMBDA-LIST and ARGUMENT-PRECEDENCE-ORDER (APO-PARAMS, a list of param
names or nil) to GF via %set-gf-lambda-list-info. Performs congruence checking
against existing methods and invalidates the dispatch cache (CLHS 7.6.4)."
  (let* ((required (%ensure-gf-required-params lambda-list))
         (state :required)
         (req 0) (opt 0) (rest-p nil) (key-p nil) (aok-p nil) (kw-names nil))
    (dolist (p lambda-list)
      (cond
        ((eq p '&optional) (setf state :optional))
        ((member p '(&rest &body)) (setf state :rest))
        ((eq p '&key) (setf key-p t) (setf state :key))
        ((eq p '&allow-other-keys) (setf aok-p t))
        ((eq p '&aux) (setf state :aux))
        (t (case state
             (:required (incf req))
             (:optional (incf opt))
             (:rest (setf rest-p t))
             (:key (push (if (consp p) (if (consp (car p)) (caar p) (car p)) p) kw-names))
             (otherwise nil)))))
    ;; :argument-precedence-order must be a permutation of the required params.
    (let ((apo-indices nil))
      (when apo-params
        (dolist (p apo-params)
          (unless (member p required) (error 'program-error)))
        (dolist (p required)
          (unless (member p apo-params) (error 'program-error)))
        (setf apo-indices (mapcar (lambda (p) (position p required)) apo-params)))
      (%set-gf-lambda-list-info gf req opt
                                (if rest-p t nil) (if key-p t nil) (if aok-p t nil)
                                (nreverse kw-names)
                                apo-indices lambda-list))))

(defun %ensure-gf-lambda-list (gf)
  (funcall (symbol-function (find-symbol "FUNCTION-LAMBDA-LIST" "DOTCL")) gf))

(defun ensure-generic-function (name &rest args)
  ;; AMOP: through ENSURE-GENERIC-FUNCTION-USING-CLASS once the program has a method
  ;; on it that applies; until then straight to the work.
  (let ((existing (and (fboundp name)
                       (let ((fn (fdefinition name)))
                         (and (typep fn 'generic-function) fn)))))
    (if (%egf-overridden-p existing)
        (%egf-via-protocol name existing args nil)
        (apply #'%ensure-generic-function-core name args))))

(defun %ensure-generic-function-core (name &rest args)
  ;; Odd number of keyword args -> program-error
  (when (oddp (length args))
    (error 'program-error))
  (let ((lambda-list-p nil)
        (lambda-list nil)
        (apo-p nil)
        (apo-params nil)
        (doc-p nil)
        (doc nil)
        (mc-p nil)
        (mc nil)
        (decl-p nil)
        (decl nil)
        (method-class nil)
        (gf-class nil))
    ;; Manual keyword parsing
    (do ((rest args (cddr rest)))
        ((null rest))
      (cond
        ((eq (car rest) :lambda-list)
         (setf lambda-list (cadr rest) lambda-list-p t))
        ((eq (car rest) :argument-precedence-order)
         (setf apo-params (cadr rest) apo-p t))
        ((and (eq (car rest) :documentation) (not doc-p))
         (setf doc (cadr rest) doc-p t))
        ((and (eq (car rest) :method-combination) (not mc-p))
         (setf mc (cadr rest) mc-p t))
        ((and (eq (car rest) :declarations) (not decl-p))
         (setf decl (cadr rest) decl-p t))
        ((and (eq (car rest) :method-class) (null method-class))
         (setf method-class (cadr rest)))
        ((and (eq (car rest) :generic-function-class) (null gf-class))
         (setf gf-class (let ((c (cadr rest)))
                          (if (symbolp c) (find-class c) c))))))
    ;; The standard class needs no MAKE-INSTANCE: %MAKE-GF builds exactly that.
    (when (eq gf-class (find-class 'standard-generic-function))
      (setf gf-class nil))
    ;; If already fbound: must be a GF; apply lambda-list / precedence updates
    ;; in place (CLHS: ensure-generic-function reinitializes the existing GF).
    ;; :documentation is stored once the GF is installed, the way DEFGENERIC
    ;; stores its option, so the name and the GF object both answer it.
    (let ((gf (if (fboundp name)
                  (let ((fn (fdefinition name)))
                    (unless (typep fn 'generic-function) (error 'program-error))
                    ;; AMOP would CHANGE-CLASS the existing generic function, and a
                    ;; generic function's class cannot be changed (SBCL signals too).
                    ;; Keeping the old class silently is what hid the option before.
                    (when (and gf-class (not (eq (class-of fn) gf-class)))
                      (error "ENSURE-GENERIC-FUNCTION: ~S is already a generic function of class ~S; ~
                              its class cannot be changed to ~S."
                             name (class-name (class-of fn)) (class-name gf-class)))
                    (when (or lambda-list-p apo-p)
                      (%ensure-gf-apply-lambda-list
                       fn
                       (if lambda-list-p lambda-list (%ensure-gf-lambda-list fn))
                       apo-params))
                    fn)
                  ;; Create new GF
                  (let* ((ll (cond (lambda-list-p lambda-list)
                                   (apo-p apo-params)
                                   (t '())))
                         (arity (length (%ensure-gf-required-params ll)))
                         ;; AMOP: the name and lambda list reach an instance of
                         ;; the requested class as initargs, as with DEFGENERIC.
                         (gf (%register-gf-if-absent
                              name
                              (if gf-class
                                  (make-instance gf-class :name name :lambda-list ll)
                                  (%make-gf name arity)))))
                    (setf (fdefinition name) gf)
                    (when (or lambda-list-p apo-p)
                      (%ensure-gf-apply-lambda-list gf ll apo-params))
                    gf))))
      ;; :METHOD-COMBINATION is a method combination object (CLHS): the generic
      ;; function takes its type and options, as DEFGENERIC's option does.
      (when (and mc-p mc)
        (%ensure-gf-apply-method-combination gf mc))
      (when method-class
        (%set-gf-method-class gf (if (symbolp method-class) (find-class method-class) method-class)))
      ;; :DECLARATIONS are the generic function's declarations, as DEFGENERIC's (declare ...) option.
      (when decl-p
        (%set-gf-declarations gf decl))
      (when doc-p
        (setf (documentation name 'function) doc))
      gf)))

(defun %ensure-gf-apply-method-combination (gf mc)
  (let ((type-name (if (symbolp mc) mc (method-combination-name mc)))
        (options (if (symbolp mc) nil (method-combination-options mc))))
    (%set-method-combination gf type-name)
    (%set-method-combination-order
     gf (and (consp options) (symbolp (car options))
             (string= (symbol-name (car options)) "MOST-SPECIFIC-LAST")
             (car options)))
    (%set-method-combination-args gf (copy-list options))
    gf))

;;; --- CLHS 3.2.4.2: make-load-form protocol ---

(defgeneric make-load-form (object &optional environment))

(defun make-load-form-saving-slots (object &key slot-names environment allow-other-keys)
  (declare (ignore environment allow-other-keys))
  (let* ((class (class-of object))
         (all-slots (class-slots class))
         (slots (if slot-names
                    (remove-if-not (lambda (sd)
                                     (member (slot-definition-name sd) slot-names))
                                   all-slots)
                    (remove-if (lambda (sd)
                                 (eq (slot-definition-allocation sd) :class))
                               all-slots)))
         (bound-slots (remove-if-not (lambda (sd)
                                       (slot-boundp object (slot-definition-name sd)))
                                     slots))
         (new-var (gensym "NEW")))
    ;; Return a single combined creation form with nil init form (CLHS-compliant).
    ;; Using allocate-instance + slot-value setf in one let form avoids the need
    ;; for the FASL emitter to handle a separate init form for struct objects.
    (values
     `(let ((,new-var (allocate-instance (find-class ',(class-name class)))))
        ,@(mapcar (lambda (sd)
                    (let ((name (slot-definition-name sd)))
                      `(setf (slot-value ,new-var ',name)
                             ',(slot-value object name))))
                  bound-slots)
        ,new-var)
     nil)))

;;; --- MOP: allow AMOP initargs for standard-generic-function and standard-method ---
;;; Per AMOP, make-instance 'standard-generic-function and 'standard-method accept
;;; these keyword args. The :before methods accept &allow-other-keys so that
;;; ValidateInitargs passes; the actual protocol implementation is a stub.

(defmethod initialize-instance :before ((gf standard-generic-function)
                                        &rest all-keys
                                        &key lambda-list argument-precedence-order
                                        declarations documentation method-class
                                        method-combination name
                                        &allow-other-keys)
  (declare (ignore all-keys lambda-list argument-precedence-order declarations
                   documentation method-class method-combination name)))

(defmethod initialize-instance :before ((m standard-method)
                                        &rest all-keys
                                        &key qualifiers lambda-list specializers
                                        function documentation
                                        &allow-other-keys)
  (declare (ignore all-keys qualifiers lambda-list specializers function documentation)))


;;; --- typed dotnet:invoke -> direct callvirt (compiler-macro surface) ---
;; When the receiver (and every argument) carries a static .NET type via
;; (the (dotnet "Type.FullName") expr), lower (dotnet:invoke ...) to the
;; %dotnet-call-direct codegen target (resolved overload + direct callvirt, no
;; InvokeMember). Otherwise decline so the normal dynamic interop path is used.
;; Registered at boot under a (find-package "DOTNET") guard because the SBCL
;; cross-compile host has no DOTNET package / DOTNET:INVOKE symbol.
(defun %dotnet-the-type (x)
  "If X is (the (dotnet \"T\") EXPR), return (cons \"T\" EXPR), else NIL."
  (and (consp x) (consp (cdr x)) (consp (cddr x)) (null (cdddr x))
       (symbolp (car x)) (string= (symbol-name (car x)) "THE")
       (let ((spec (cadr x)))
         (and (consp spec) (consp (cdr spec)) (null (cddr spec))
              (symbolp (car spec)) (string= (symbol-name (car spec)) "DOTNET")
              (stringp (cadr spec))
              (cons (cadr spec) (caddr x))))))

(defun %dotnet-in-pkg (sym name)
  "True when symbol SYM is named NAME in the DOTNET package."
  (and (symbolp sym) (string= (symbol-name sym) name)
       (let ((p (symbol-package sym)))
         (and p (string= (package-name p) "DOTNET")))))

(defun %dotnet-static-type (x &optional env)
  "If X statically denotes a typed .NET value, return (cons \"T\" EXPR) where
EXPR evaluates to a .NET object of type \"T\". Recognizes:
  (the (dotnet \"T\") E)   -> E is already a .NET object  (cons \"T\" E)
  (dotnet:box E \"T\")      -> the box form yields a LispDotNetBoxed of T
  (dotnet:new \"T\" ...)    -> the new form yields a LispDotNetObject of T
  bare symbol VAR         -> when ENV maps VAR's name to a type (a let/let*-bound
                             local whose init was one of the above); the symbol
                             itself evaluates to the typed object  (cons \"T\" VAR)
  (dotnet:invoke R \"M\" ...) -> when R is itself statically typed and M's return
                             type is a directable .NET reference/value type, the
                             whole call yields a LispDotNetObject of that type
                             (method chaining)  (cons RETURN-TYPE FORM)
For box/new the whole form is the EXPR (it produces the wrapped object), so the
typed direct call works without an explicit THE (dotcl/dotcl#42). ENV is the .NET
type environment supplied by the compiler (compiler/cil-compiler.lisp:
DOTNET-VALID-TYPED-LOCALS), an alist (name-string . type-string)."
  (or (%dotnet-the-type x)
      (and (symbolp x) env
           (let ((ty (cdr (assoc (symbol-name x) env :test #'string=))))
             (and ty (cons ty x))))
      (and (consp x)
           (cond
             ;; (dotnet:box E "T"): literal type in 3rd position
             ((and (%dotnet-in-pkg (car x) "BOX")
                   (consp (cdr x)) (consp (cddr x)) (null (cdddr x))
                   (stringp (caddr x)))
              (cons (caddr x) x))
             ;; (dotnet:new "T" ...): literal type in 2nd position
             ((and (%dotnet-in-pkg (car x) "NEW")
                   (consp (cdr x)) (stringp (cadr x)))
              (cons (cadr x) x))
             ;; (dotnet:invoke R "M" ...): typed-return propagation
             ((%dotnet-in-pkg (car x) "INVOKE")
              (let ((rty (%dotnet-invoke-return-type x env)))
                (and rty (cons rty x))))
             ;; (dotnet:static "T" "M" ...): the same, for a static member
             ((%dotnet-in-pkg (car x) "STATIC")
              (let ((rty (%dotnet-static-return-type x env)))
                (and rty (cons rty x))))
             (t nil)))))

(defun %dotnet-typed-args (args env)
  "When every form of ARGS is statically typed, (values PARAM-TYPES EXPRS T)."
  (let ((param-types '()) (exprs '()))
    (dolist (a args (values (nreverse param-types) (nreverse exprs) t))
      (let ((at (%dotnet-static-type a env)))
        (if at
            (progn (push (car at) param-types) (push (cdr at) exprs))
            (return (values nil nil nil)))))))

(defun %dotnet-static-return-type (x env)
  "Like %DOTNET-INVOKE-RETURN-TYPE, for (dotnet:static \"T\" \"M\" ARG...)."
  (and (consp (cdr x)) (stringp (cadr x))
       (consp (cddr x)) (stringp (caddr x))
       (multiple-value-bind (param-types exprs ok) (%dotnet-typed-args (cdddr x) env)
         (declare (ignore exprs))
         (and ok (%dotnet-method-return-type (cadr x) (caddr x) param-types t)))))

(defun %dotnet-invoke-return-type (x env)
  "If X is (dotnet:invoke R \"M\" ARG...) with a statically typed receiver R and
fully statically typed arguments, and M's resolved return type is directable
(marshals to a LispDotNetObject; see runtime %DOTNET-METHOD-RETURN-TYPE), return
that return-type string; else NIL. Mutually recursive with %DOTNET-STATIC-TYPE so
chains of any depth resolve. The inner call need not itself lower to a direct
callvirt: both the direct and the dynamic path return a LispDotNetObject of the
return type, so the OUTER direct dispatch is sound either way."
  (let ((recv (cadr x)) (method (caddr x)) (args (cdddr x)))
    (and (stringp method)
         (let ((rt (%dotnet-static-type recv env)))
           (and rt
                (let ((param-types '()) (ok t))
                  (dolist (a args)
                    (let ((at (%dotnet-static-type a env)))
                      (if at (push (car at) param-types) (setf ok nil))))
                  (and ok
                       (%dotnet-method-return-type
                        (car rt) method (reverse param-types)))))))))

(defun %dotnet-invoke-direct-cm (form env)
  "Compiler macro for DOTNET:INVOKE: rewrite a fully type-declared call to
%DOTNET-CALL-DIRECT; decline (return FORM) otherwise. The receiver and each
argument may carry their type via THE, DOTNET:BOX, or DOTNET:NEW, or be a bare
local variable whose type is known from its let/let* init form (ENV, the compiler-
supplied .NET type environment). The lowering is optimistic: the assembler resolves
the exact overload and silently falls back to the dynamic path when it can't
(unresolvable / runtime-defined type, value-type receiver, or no matching
overload), so this never changes behaviour, only speed."
  (let ((recv (cadr form)) (method (caddr form)) (args (cdddr form)))
    (let ((rt (and (stringp method) (%dotnet-static-type recv env))))
      (if (not rt)
          form
          (let ((param-types '()) (arg-exprs '()) (ok t))
            (dolist (a args)
              (let ((at (%dotnet-static-type a env)))
                (if at
                    (progn (push (car at) param-types) (push (cdr at) arg-exprs))
                    (setf ok nil))))
            (if ok
                `(%dotnet-call-direct ,(car rt) ,method ,(reverse param-types)
                                      ,(cdr rt) ,@(reverse arg-exprs))
                form))))))

(defun %dotnet-static-direct-cm (form env)
  "Compiler macro for DOTNET:STATIC: with a literal type and member name and every
argument statically typed (see %DOTNET-INVOKE-DIRECT-CM), rewrite to
%DOTNET-STATIC-DIRECT, which the assembler resolves to a direct call, getter or
field load, falling back to the dynamic path when it cannot."
  (let ((type (cadr form)) (member (caddr form)))
    (if (not (and (stringp type) (stringp member)))
        form
        (multiple-value-bind (param-types exprs ok) (%dotnet-typed-args (cdddr form) env)
          (if ok
              `(%dotnet-static-direct ,type ,member ,param-types ,@exprs)
              form)))))

(let ((pkg (find-package "DOTNET")))
  (when pkg
    (let ((sym (find-symbol "INVOKE" pkg)))
      (when sym (%register-compiler-macro-rt sym #'%dotnet-invoke-direct-cm)))
    (let ((sym (find-symbol "STATIC" pkg)))
      (when sym (%register-compiler-macro-rt sym #'%dotnet-static-direct-cm)))))

;;; dotnet:handler-bind: handler-bind that dispatches on specific .NET exception
;;; types (dotcl/dotcl#45). Each clause is ("Type.Name" (var) body...). When a
;;; condition wraps a raw .NET exception whose CLR type is the named type or a
;;; subtype (dotnet:exception-typep), the matching clause runs; the clause body is
;;; expected to transfer control (return-from / invoke-restart) as in cl:handler-bind.
;;; Non-matching / non-.NET conditions propagate.
;;;
;;; Registered at load time via find-package/intern (no literal dotnet: prefix) so
;;; the SBCL cross-compile host, which has no DOTNET package and would otherwise
;;; read-suppress a #+dotcl form right out of the core, compiles it fine; it runs
;;; when the built core loads and DOTNET exists. The resolved exception-typep symbol
;;; is spliced into the expansion, so the macro body needs no dotnet: literal either.
(let ((pkg (find-package "DOTNET")))
  (when pkg
    (let ((hb  (intern "HANDLER-BIND" pkg))
          (etp (find-symbol "EXCEPTION-TYPEP" pkg)))
      (when etp
        (export hb pkg)
        (setf (gethash hb *macros*)
              (lambda (form)
                ;; form = (dotnet:handler-bind (clause ...) body ...)
                (let ((clauses (cadr form))
                      (body (cddr form))
                      (cvar (gensym "DNHB-C")))
                  `(handler-bind
                       ((error (lambda (,cvar)
                                 (cond
                                   ,@(loop for cl in clauses
                                           collect `((,etp ,cvar ,(car cl))
                                                     (let ((,(caadr cl) ,cvar))
                                                       ,@(cddr cl))))))))
                     ,@body))))))))

;;; dotnet:->: a left-to-right member chain, so nested interop reads in call order:
;;;   (dotnet:-> uri "Host" ("Substring" 0 7) "ToUpper")
;;; instead of the inside-out
;;;   (dotnet:invoke (dotnet:invoke (dotnet:invoke uri "Host") "Substring" 0 7) "ToUpper")
;;; A step is a member name, or (member-name arg...) to pass arguments. Property and
;;; field reads need no getter prefix, dotnet:invoke resolves those too, and the
;;; whole chain is a place: (setf (dotnet:-> sb "Capacity") 64).
;;;
;;; dotnet:doto: apply several members to ONE object and return it:
;;;   (dotnet:doto sb ("Append" "a") ("Append" "b"))
;;;
;;; Member names are strings because the Lisp reader upcases bare symbols while .NET
;;; member names are case-sensitive; a symbol is accepted and contributes its name
;;; verbatim, so |Host| works and HOST (from bare host) correctly does not.
;;;
;;; Registered at load time via find-package/intern, like dotnet:handler-bind above:
;;; the SBCL cross-compile host has no DOTNET package.
(defun %dotnet-member-name (x)
  "Member designator in a dotnet chain step: a string verbatim, a symbol's name."
  (cond ((stringp x) x)
        ((symbolp x) (symbol-name x))
        (t x)))

(defun %dotnet-chain-step (invoke-sym target step)
  "One chain step applied to TARGET: (INVOKE target \"Name\" arg...)."
  (if (consp step)
      (list* invoke-sym target (%dotnet-member-name (car step)) (cdr step))
      (list invoke-sym target (%dotnet-member-name step))))

(let ((pkg (find-package "DOTNET")))
  (when pkg
    (let ((chain (intern "->" pkg))
          (doto (intern "DOTO" pkg))
          (inv (find-symbol "INVOKE" pkg)))
      (when inv
        (export chain pkg)
        (export doto pkg)
        (setf (gethash chain *macros*)
              (lambda (form)
                (let ((expr (cadr form)))
                  (dolist (step (cddr form) expr)
                    (setf expr (%dotnet-chain-step inv expr step))))))
        (setf (gethash doto *macros*)
              (lambda (form)
                (let ((obj (gensym "DOTO")))
                  `(let ((,obj ,(cadr form)))
                     ,@(mapcar (lambda (step) (%dotnet-chain-step inv obj step))
                               (cddr form))
                     ,obj))))))))

;;; ============================================================
;;; MACROEXPAND-ALL (exported as dotcl-cltl2:macroexpand-all)
;;; ============================================================
;;; A code walker that expands every macro form in FORM, including macros and
;;; symbol macros introduced by local MACROLET / SYMBOL-MACROLET. MACROEXPAND-1
;;; already reads a reified environment shaped (macros-ht . symbol-macros-ht)
;;; keyed by symbol NAME, which is what the compiler hands to &environment, so
;;; the walker carries tables of that shape and shadows them per scope.
;;;
;;; Scope tracking is what a structural walker cannot do: a lexical variable
;;; shadows a symbol macro of the same name, and FLET/LABELS shadow a global
;;; macro, so both must remove the binding on the way down.

(defun %mea-copy (ht)
  (let ((new (make-hash-table :test 'equal)))
    (when ht (maphash (lambda (k v) (setf (gethash k new) v)) ht))
    new))

(defun %mea-shadow (ht names)
  ;; Local functions hide a macro of the same name (the macro table is keyed by
  ;; name).
  (if (null names)
      ht
      (let ((new (%mea-copy ht)))
        (dolist (n names new)
          (when (symbolp n) (remhash (symbol-name n) new))))))

(defun %mea-shadow-vars (ht names)
  ;; Variables hide a symbol macro of the same name, a global one included: the
  ;; symbol-macro table (keyed by symbol) gets a shadow entry for each, which
  ;; MACROEXPAND-1 reads as "a variable here, do not expand".
  (if (null names)
      ht
      (let ((new (%mea-copy ht)))
        (dolist (n names new)
          (when (and n (symbolp n))
            ;; Replaces an outer SYMBOL-MACROLET binding of N: this one is inner.
            (setf (gethash n new) (cons *symbol-macro-shadow-marker* n)))))))

(defun %mea-ll-vars (ll)
  ;; Variables a lambda list binds, so they can shadow symbol macros.
  (let ((vars '()))
    (dolist (x ll (nreverse vars))
      (cond ((member x '(&optional &rest &key &aux &allow-other-keys &body
                         &whole &environment)))
            ((symbolp x) (push x vars))
            ((consp x)
             (let ((head (car x)))
               (cond ((symbolp head) (push head vars))
                     ;; ((:key var) default svar)
                     ((and (consp head) (symbolp (cadr head))) (push (cadr head) vars))))
             (when (and (cddr x) (symbolp (caddr x))) (push (caddr x) vars)))))))

;; The environment of the form being expanded, as the walker hands it to
;; MACROEXPAND-1. A local expander is stored in a name-keyed table and so is
;; called with the form only; it reads its &environment value from here.
(defvar *%mea-env* nil)

(defun %mea-macroexpand-1 (form env)
  (let ((*%mea-env* env))
    (macroexpand-1 form env)))

(defun %mea-strip-env (ll)
  ;; Split &environment VAR out of a macrolet lambda list: returns the list
  ;; without it, and VAR (or NIL).
  (let ((out '()) (rest ll) (var nil))
    (loop while rest do
      (if (eq (car rest) '&environment)
          (progn (setq var (cadr rest)) (setq rest (cddr rest)))
          (progn (push (car rest) out) (setq rest (cdr rest)))))
    (values (nreverse out) var)))

(defun %mea-macrolet-expander (name ll body)
  ;; Build the expander MACROEXPAND-1 will call: it receives the whole form.
  (declare (ignorable name))
  (multiple-value-bind (clean env-var) (%mea-strip-env ll)
    (let* ((whole (gensym "WHOLE"))
           (binds (append (and env-var (list (list env-var '*%mea-env*)))
                          (and (eq (car clean) '&whole)
                               (list (list (cadr clean) whole)))))
           (dll (if (eq (car clean) '&whole) (cddr clean) clean)))
      (eval (list 'lambda (list whole)
                  (list* 'let binds
                         (append (and env-var
                                      (list (list 'declare (list 'ignorable env-var))))
                                 (list (list* 'destructuring-bind dll
                                              (list 'cdr whole) body)))))))))

(defun %mea-body (body macros symbol-macros fns)
  ;; Walk a body, leaving (declare ...) forms untouched.
  (mapcar (lambda (f)
            (if (and (consp f) (eq (car f) 'declare))
                f
                (%mea f macros symbol-macros fns)))
          body))

(defun %mea-list (forms macros symbol-macros fns)
  (mapcar (lambda (f) (%mea f macros symbol-macros fns)) forms))

(defun %mea-lambda-tail (rest macros symbol-macros fns)
  ;; (lambda-list . body) shared by LAMBDA, FLET/LABELS definitions.
  (let* ((ll (car rest))
         (vars (%mea-ll-vars ll))
         (sm (%mea-shadow-vars symbol-macros vars)))
    (cons ll (%mea-body (cdr rest) macros sm fns))))

(defun %mea (form macros symbol-macros fns)
  (cond
    ;; A symbol may be a symbol macro, unless lexically shadowed (handled by
    ;; the callers that bind variables).
    ((symbolp form)
     (if (and form (not (eq form t)) (not (keywordp form)))
         (multiple-value-bind (exp expanded)
             (%mea-macroexpand-1 form (cons macros symbol-macros))
           (if (and expanded (not (equal exp form)))
               (%mea exp macros symbol-macros fns)
               form))
         form))
    ((atom form) form)
    (t
     (let ((head (car form)))
       ;; Expand macro calls first, but never a name shadowed by a local
       ;; function binding (FLET/LABELS beat a global macro of the same name).
       (when (and (symbolp head) (not (member head fns))
                  ;; LAMBDA is a macro yielding #'(lambda ...), but a walker
                  ;; keeps the LAMBDA form itself (SBCL's does too), and a
                  ;; ((lambda ...) args) operator must stay a lambda expression.
                  (not (eq head 'lambda)))
         (multiple-value-bind (exp expanded)
             (%mea-macroexpand-1 form (cons macros symbol-macros))
           ;; A fixed-point expansion is an ordinary call: walk its subforms.
           (when (and expanded (not (equal exp form)))
             (return-from %mea (%mea exp macros symbol-macros fns)))))
       (case head
         ((quote go declare) form)
         ((function)
          (if (and (consp (cadr form)) (eq (car (cadr form)) 'lambda))
              (list 'function (cons 'lambda (%mea-lambda-tail (cdr (cadr form))
                                                              macros symbol-macros fns)))
              form))
         ((lambda) (cons 'lambda (%mea-lambda-tail (cdr form) macros symbol-macros fns)))
         ((let let*)
          (let* ((binds (cadr form))
                 (walked (mapcar (lambda (b)
                                   (if (consp b)
                                       (list (car b) (%mea (cadr b) macros symbol-macros fns))
                                       b))
                                 binds))
                 (vars (mapcar (lambda (b) (if (consp b) (car b) b)) binds))
                 (sm (%mea-shadow-vars symbol-macros vars)))
            (list* head walked (%mea-body (cddr form) macros sm fns))))
         ((flet labels)
          (let* ((defs (cadr form))
                 (names (mapcar (lambda (d) (car d)) defs))
                 ;; LABELS definitions see each other; FLET's do not.
                 (inner-fns (if (eq head 'labels) (append names fns) fns))
                 (walked (mapcar (lambda (d)
                                   (cons (car d)
                                         (%mea-lambda-tail (cdr d) macros symbol-macros
                                                           inner-fns)))
                                 defs))
                 (body-macros (%mea-shadow macros names)))
            (list* head walked
                   (%mea-body (cddr form) body-macros symbol-macros
                              (append names fns)))))
         ((macrolet)
          (let ((new (%mea-copy macros)))
            (dolist (d (cadr form))
              (setf (gethash (symbol-name (car d)) new)
                    (%mea-macrolet-expander (car d) (cadr d) (cddr d))))
            ;; The macrolet itself disappears: its body is walked with the
            ;; definitions in scope, which is the point of the whole exercise.
            (let ((walked (%mea-body (cddr form) new symbol-macros fns)))
              (if (= (length walked) 1) (car walked) (cons 'progn walked)))))
         ((symbol-macrolet)
          (let ((new (%mea-copy symbol-macros)))
            (dolist (d (cadr form))
              (setf (gethash (car d) new) (cadr d)))
            (let ((walked (%mea-body (cddr form) macros new fns)))
              (if (= (length walked) 1) (car walked) (cons 'progn walked)))))
         ((setq)
          ;; A symbol macro in the place turns SETQ into SETF (CLHS 5.1.2.4).
          (let ((out '()) (rest (cdr form)))
            (loop while rest do
              (let* ((place (car rest))
                     (value (%mea (cadr rest) macros symbol-macros fns))
                     (sm (and (symbolp place)
                              (let ((e (gethash place symbol-macros)))
                                (and e (not (%symbol-macro-shadow-entry-p e)) e)))))
                (if sm
                    (push (%mea (list 'setf sm value) macros symbol-macros fns) out)
                    (progn (push place out) (push value out))))
              (setq rest (cddr rest)))
            (let ((parts (nreverse out)))
              (if (and parts (consp (car parts)))
                  (if (= (length parts) 1) (car parts) (cons 'progn parts))
                  (cons 'setq parts)))))
         ((block catch throw return-from the multiple-value-call
           multiple-value-prog1 unwind-protect progn locally eval-when if)
          ;; Forms whose first subform is a name/keyword rather than a form.
          (case head
            ((block return-from)
             (list* head (cadr form) (%mea-list (cddr form) macros symbol-macros fns)))
            ((the) (list 'the (cadr form) (%mea (caddr form) macros symbol-macros fns)))
            ((eval-when)
             (list* 'eval-when (cadr form) (%mea-body (cddr form) macros symbol-macros fns)))
            ((locally) (list* 'locally (%mea-body (cdr form) macros symbol-macros fns)))
            (t (cons head (%mea-list (cdr form) macros symbol-macros fns)))))
         ((tagbody)
          (cons 'tagbody
                (mapcar (lambda (f)
                          (if (or (symbolp f) (integerp f))
                              f
                              (%mea f macros symbol-macros fns)))
                        (cdr form))))
         ((progv)
          (list* 'progv (%mea-list (cdr form) macros symbol-macros fns)))
         ((load-time-value)
          (list* 'load-time-value (%mea (cadr form) macros symbol-macros fns) (cddr form)))
         (t
          ;; Ordinary call. ((lambda ...) args) keeps its operator walked too.
          (if (consp head)
              (cons (%mea head macros symbol-macros fns)
                    (%mea-list (cdr form) macros symbol-macros fns))
              (cons head (%mea-list (cdr form) macros symbol-macros fns)))))))))

(defun %macroexpand-all (form &optional env)
  "Expand every macro in FORM, including ones from local MACROLET /
SYMBOL-MACROLET. ENV is an environment as handed to &environment; its macro
and symbol-macro scope is used as the starting point."
  (let ((macros (cond ((consp env) (car env))
                      ((hash-table-p env) env)
                      (t nil)))
        (symbol-macros (and (consp env) (cdr env)))
        (fns '()))
    ;; The CAR of a compiler / interpreter environment is the alist of lexical
    ;; operator bindings, innermost first: (NAME . EXPANDER) for a MACROLET,
    ;; (NAME) for a local function hiding a macro.
    (when (consp macros)
      (let ((ht (make-hash-table :test 'equal)) (seen '()))
        (dolist (e macros)
          (when (and (consp e) (symbolp (car e)) (not (member (car e) seen)))
            (push (car e) seen)
            (if (cdr e)
                (setf (gethash (symbol-name (car e)) ht) (cdr e))
                (push (car e) fns))))
        (setq macros ht)))
    (%mea form
          (%mea-copy (and (hash-table-p macros) macros))
          (%mea-copy (and (hash-table-p symbol-macros) symbol-macros))
          fns)))

;;; --- xref (who-calls) runtime tables ---
;;;
;;; The compiler records CALLER->CALLEE edges, and the global variables and
;;; macros the body uses, while compiling each named function, and plants a
;;; load-time (dotcl:%xref-note caller callees [uses]) call in the compiled
;;; output. The tables live here; registration replaces the
;;; caller's whole edge set, so redefinition / fasl reload drops stale edges
;;; naturally. Keys are function names: symbols or (setf sym) lists; hence
;;; EQUAL tables (equal on interned symbols is identity).
;;; DOTCL-package names are interned at load time, not written with dotcl:
;;; reader syntax, because the SBCL cross-compile host has no DOTCL package.

(defvar *xref-callee-table* (make-hash-table :test 'equal)
  "caller name -> list of callee names (compile-order).")

(defvar *xref-caller-table* (make-hash-table :test 'equal)
  "callee name -> list of caller names.")

(defvar *xref-lock* (%make-lock "dotcl-xref"))

(defvar *xref-use-tables* (list (cons :references (make-hash-table :test 'equal))
                                  (cons :sets (make-hash-table :test 'equal))
                                  (cons :binds (make-hash-table :test 'equal))
                                  (cons :macroexpands (make-hash-table :test 'equal)))
  "kind -> (name -> list of caller names), for the uses besides calls.")

(defvar *xref-caller-uses* (make-hash-table :test 'equal)
  "caller name -> its uses as (KIND (NAME ...) ...).")

(defun %xref-use-table (kind)
  (cdr (assoc kind *xref-use-tables*)))

(defvar *xref-pending* '()
  "Registrations not yet in the tables, newest first: (CALLER CALLEES USES).
   Loading only queues them; the first query after a load indexes them.")

(defvar *xref-pending-count* 0
  "Length of *XREF-PENDING*.")

(defconstant +xref-pending-limit+ 8192
  "Queued registrations beyond this are indexed at once, so a program that
   compiles in a loop does not grow the queue without bound.")

(defconstant +xref-pending-load-limit+ 65536
  "The limit for registrations that loading queues (a packed string, not a name).
   Reading them back costs about as much as loading the code that queued them,
   and most programs never ask, so loading does not index them at the lower limit;
   a program that loads files in a loop still stays bounded.")

(defun %xref-note (caller &optional callees uses)
  "Replace CALLER's recorded callee set with CALLEES, and its other uses (a
   plist of :REFERENCES, :SETS, :BINDS and :MACROEXPANDS to lists of names)
   with USES. Called from compiled code at load time; also usable directly.
   Compiled code passes a string instead of CALLER, holding all three, which is
   read back when the registration is indexed."
  (%acquire-lock *xref-lock* t)
  (unwind-protect
       (progn (push (list caller callees uses) *xref-pending*)
              (when (> (incf *xref-pending-count*)
                     (if (stringp caller) +xref-pending-load-limit+ +xref-pending-limit+))
                (%xref-flush))
              caller)
    (%release-lock *xref-lock*)))

(defvar *xref-batch-syntax* nil
  "True while %XREF-FLUSH has standard IO syntax bound once for the whole batch.")

(defmacro %xref-with-standard-io-syntax (&body body)
  `(if *xref-batch-syntax*
       (progn ,@body)
       (with-standard-io-syntax ,@body)))

(defun %xref-unpack (packed)
  "(CALLER CALLEES . USES) from a string the compiler's %XREF-PACK made, or NIL
   when it no longer reads (its package is gone)."
  (ignore-errors
    (multiple-value-bind (pname pos) (read-from-string packed)
      ;; A registration made inside a package unit starts with "UNIT!PACKAGE": it is
      ;; read in that unit, or the symbols of the unit's packages would be interned in
      ;; the global package of the same name.
      (let* ((bang (position #\! pname))
             (unit (and bang (> bang 0) (subseq pname 0 bang)))
             (unit-call (and unit (find-symbol "%CALL-IN-PACKAGE-UNIT-NAMED" "DOTCL")))
             (reader
               (lambda (name)
                 (let ((pkg (find-package name)))
                   (when pkg
                     (%xref-with-standard-io-syntax
                       (let ((*package* pkg) (*read-eval* nil))
                         (values (read-from-string packed t nil :start pos)))))))))
        (let ((r (if (and unit-call (fboundp unit-call))
                     (funcall unit-call unit
                              (lambda () (or (funcall reader (subseq pname (1+ bang))) :none)))
                     :not-found)))
          (case r
            (:not-found (funcall reader pname))
            (:none nil)
            (t r)))))))

(defun %xref-index-1 (caller callees uses)
  (when (stringp caller)
    (let ((all (%xref-unpack caller)))
      (unless all (return-from %xref-index-1 nil))
      (setf caller (first all) callees (second all) uses (cddr all))))
  ;; drop the old edges of this caller from the reverse indexes
  (dolist (old (gethash caller *xref-callee-table*))
    (setf (gethash old *xref-caller-table*)
          (remove caller (gethash old *xref-caller-table*) :test #'equal)))
  (setf (gethash caller *xref-callee-table*) callees)
  ;; The old edges are gone, so CALLER is in none of these lists: a plain PUSH
  ;; (PUSHNEW walked the whole list, which for a name every function mentions
  ;; is every function loaded so far).
  (dolist (callee (remove-duplicates callees :test #'equal))
    (push caller (gethash callee *xref-caller-table*)))
  (loop for (kind names) on (gethash caller *xref-caller-uses*) by #'cddr
        for table = (%xref-use-table kind)
        when table
          do (dolist (name names)
               (setf (gethash name table)
                     (remove caller (gethash name table) :test #'equal))))
  (if uses
      (setf (gethash caller *xref-caller-uses*) uses)
      (remhash caller *xref-caller-uses*))
  (loop for (kind names) on uses by #'cddr
        for table = (%xref-use-table kind)
        when table
          do (dolist (name (remove-duplicates names :test #'equal))
               (push caller (gethash name table)))))

(defun %xref-flush ()
  "Index the queued registrations, oldest first. Call with *XREF-LOCK* held."
  (when *xref-pending*
    (let ((pending (nreverse *xref-pending*)))
      (setf *xref-pending* '() *xref-pending-count* 0)
      ;; One readtable copy and one set of IO variable bindings for the batch,
      ;; not one per registration.
      (with-standard-io-syntax
        (let ((*xref-batch-syntax* t))
          (dolist (p pending)
            (%xref-index-1 (first p) (second p) (third p))))))))

(defun %xref-scope (name value)
  "What (%XREF-SCOPE 'NAME FORM) evaluates to when it is not compiled: VALUE."
  (declare (ignore name))
  value)

(defun %xref-who-uses (kind name)
  (%acquire-lock *xref-lock* t)
  (unwind-protect
       (let ((table (%xref-use-table kind)))
         (%xref-flush)
         (and table (copy-list (gethash name table))))
    (%release-lock *xref-lock*)))

(defun %xref-who-references (name)
  "List of function names whose definitions read the global variable NAME."
  (%xref-who-uses :references name))

(defun %xref-who-sets (name)
  "List of function names whose definitions assign the global variable NAME."
  (%xref-who-uses :sets name))

(defun %xref-who-binds (name)
  "List of function names whose definitions bind the special variable NAME."
  (%xref-who-uses :binds name))

(defun %xref-who-macroexpands (name)
  "List of function names whose definitions expand the global macro NAME."
  (%xref-who-uses :macroexpands name))

(defun %xref-who-calls (name)
  "List of function names whose definitions call (or take #' of) NAME."
  (%acquire-lock *xref-lock* t)
  (unwind-protect
       (progn (%xref-flush)
              (copy-list (gethash name *xref-caller-table*)))
    (%release-lock *xref-lock*)))

(defun %xref-who-is-called-by (name)
  "List of function names that NAME's definition calls (or takes #' of)."
  (%acquire-lock *xref-lock* t)
  (unwind-protect
       (progn (%xref-flush)
              (copy-list (gethash name *xref-callee-table*)))
    (%release-lock *xref-lock*)))

(let ((pkg (find-package "DOTCL")))
  (when pkg
    (let ((note (intern "%XREF-NOTE" pkg))
          (who  (intern "WHO-CALLS" pkg))
          (by   (intern "WHO-IS-CALLED-BY" pkg)))
      (setf (symbol-function note) #'%xref-note)
      (setf (symbol-function who) #'%xref-who-calls)
      (setf (symbol-function by) #'%xref-who-is-called-by)
      (export who pkg)
      (export by pkg)
      (loop for (pname fn) in (list (list "WHO-REFERENCES" #'%xref-who-references)
                                    (list "WHO-SETS" #'%xref-who-sets)
                                    (list "WHO-BINDS" #'%xref-who-binds)
                                    (list "WHO-MACROEXPANDS" #'%xref-who-macroexpands))
            do (let ((sym (intern pname pkg)))
                 (setf (symbol-function sym) fn)
                 (export sym pkg)))
      (import (list '*record-xref* '*record-xref-standard*) pkg)
      (export (list '*record-xref* '*record-xref-standard*) pkg))))

;;; --- Default reports for the standard condition types ---
;;;
;;; A condition signalled from Lisp with slots but no :format-control -- e.g.
;;; (error 'type-error :datum 7 :expected-type 'list), which is how much of this
;;; file reports a bad argument -- printed as "#<TYPE-ERROR>": the object holds
;;; the datum and the expected type, and said neither. Conditions raised inside
;;; the runtime carry their own message and are unaffected (they are not CLOS
;;; instances, so these methods do not apply to them).
;;;
;;; The mechanism is the one DEFINE-CONDITION's :report already uses -- a
;;; PRINT-OBJECT method that only fires when *PRINT-ESCAPE* is nil -- so a user
;;; :report on a subclass overrides these by ordinary method specificity. When
;;; the instance does carry a format control, that wins: CALL-NEXT-METHOD.

(defmacro %define-condition-report ((var class) &body body)
  "PRINT-OBJECT method for CLASS that reports via BODY when printing for a
   human and no format control was supplied."
  `(defmethod print-object ((,var ,class) stream)
     (cond (*print-escape* (call-next-method))
           ;; A simple-* subclass carries its own control string: use it, the way
           ;; the report for SIMPLE-ERROR does.
           ((simple-condition-format-control ,var)
            (apply (function format) stream
                   (simple-condition-format-control ,var)
                   (simple-condition-format-arguments ,var)))
           (t ,@body))))

(%define-condition-report (c type-error)
  (format stream "The value ~s is not of type ~s"
          (type-error-datum c) (type-error-expected-type c)))

(%define-condition-report (c unbound-variable)
  (format stream "The variable ~s is unbound." (cell-error-name c)))

(%define-condition-report (c undefined-function)
  (format stream "The function ~s is undefined." (cell-error-name c)))

(%define-condition-report (c unbound-slot)
  (format stream "The slot ~s is unbound in the object ~s."
          (cell-error-name c) (unbound-slot-instance c)))

(%define-condition-report (c cell-error)
  (format stream "The cell ~s is in error." (cell-error-name c)))

(%define-condition-report (c package-error)
  (format stream "Package error on ~a." (package-error-package c)))

;;; A package error that carries its own message.
;;;
;;; PACKAGE-ERROR has no format control of its own, so signalling one with
;;; :FORMAT-CONTROL puts the text nowhere the report can reach: the standard
;;; slots are SIMPLE-CONDITION's, and PACKAGE-ERROR is not one. The message is
;;; dropped and the report falls back to "Package error on X." -- which is how
;;; every message DEFPACKAGE writes about a package ("symbol X not found in
;;; package Y") was being thrown away.
;;;
;;; Both supers, so a handler for PACKAGE-ERROR still catches it and
;;; PACKAGE-ERROR-PACKAGE still answers, while the inherited report finds the
;;; format control. SBCL has the same class for the same reason
;;; (SB-INT:SIMPLE-PACKAGE-ERROR).
(defun %check-condition-parents (name parents)
  "DEFINE-CONDITION's load-time check: every parent names a defined class that is a condition type."
  (dolist (parent parents)
    (let ((class (find-class parent nil)))
      (unless class
        (error 'program-error
               :format-control "DEFINE-CONDITION ~S: parent ~S is not defined"
               :format-arguments (list name parent)))
      (unless (subtypep parent 'condition)
        (error 'type-error
               :datum parent
               :expected-type 'condition)))))

(define-condition simple-package-error (simple-condition package-error) ())

;;; What NO-APPLICABLE-METHOD's default method signals. CLHS only requires an
;;; ERROR; a class of its own lets a handler tell this error from any other,
;;; as SBCL's SB-PCL::NO-APPLICABLE-METHOD-ERROR does.
(define-condition no-applicable-method-error (simple-error) ())

;;; What a form signals when evaluated if a macro expansion in it failed while it
;;; was compiled (see %MACROEXPANSION-FAILED). A PROGRAM-ERROR, as SBCL's
;;; SB-INT:COMPILED-PROGRAM-ERROR is: the program is what is wrong.
(define-condition compiled-program-error (simple-condition program-error) ())

(%define-condition-report (c file-error)
  (format stream "Error on file ~a." (file-error-pathname c)))

(%define-condition-report (c stream-error)
  (format stream "Stream error on ~s." (stream-error-stream c)))

(%define-condition-report (c print-not-readable)
  (format stream "The object ~a cannot be printed readably."
          (print-not-readable-object c)))

;;; Y-OR-N-P and YES-OR-NO-P ask on *QUERY-IO* and read the answer from it.
;;; They used to answer T without reading anything, so code that asks before
;;; doing something optional went ahead unasked -- including when stdin is
;;; closed, where every other implementation signals END-OF-FILE out of the
;;; READ-LINE. Unrecognised answers repeat the question, as CLHS describes.
(defun %query-yes-no (format-control arguments hint yes no)
  (loop
    (let ((io *query-io*))
      (fresh-line io)
      (when format-control
        (apply #'format io format-control arguments))
      (write-string hint io)
      (finish-output io)
      (let ((answer (string-trim '(#\Space #\Tab #\Return) (read-line io))))
        (cond ((member answer yes :test #'string-equal) (return t))
              ((member answer no :test #'string-equal) (return nil))
              (t (format io "~&Please type ~a for yes or ~a for no.~%"
                         (first yes) (first no))))))))

(defun y-or-n-p (&optional format-control &rest arguments)
  (%query-yes-no format-control arguments " (y or n) " '("y") '("n")))

(defun yes-or-no-p (&optional format-control &rest arguments)
  (%query-yes-no format-control arguments " (yes or no) " '("yes") '("no")))

;;; --- Native namestrings ---
;;;
;;; DOTCL:NATIVE-NAMESTRING and DOTCL:PARSE-NATIVE-NAMESTRING are the string a
;;; pathname is handed to the operating system as, and back -- the counterparts
;;; of SBCL's SB-EXT functions of the same names, and what UIOP's functions of
;;; the same names call on dotcl. NAMESTRING uses / on every OS; on Windows the
;;; native spelling uses \ (C:\dir\file.txt, \\server\share\... for UNC), since
;;; cmd builtins and many tools read / as an option switch. On other systems the
;;; native spelling is the Unix one, built and read component by component the
;;; way UIOP's UNIX-NAMESTRING and PARSE-UNIX-NAMESTRING do, with no wildcard
;;; syntax. The workers take the OS as an argument so either spelling can be
;;; exercised on any host.

(defun %native-unix-namestring (pathname)
  (with-output-to-string (s)
    (flet ((err () (error "NATIVE-NAMESTRING: ~S has no native namestring" pathname)))
      (let* ((dir (let ((d (pathname-directory pathname)))
                    (if (stringp d) (list :absolute d) d)))
             (name (pathname-name pathname))
             (name (and (not (eq name :unspecific)) name))
             (type (pathname-type pathname))
             (type (and (not (eq type :unspecific)) type)))
        (cond ((member dir '(nil :unspecific)))
              ((consp dir)
               (unless (member (first dir) '(:relative :absolute)) (err))
               (when (eq (first dir) :absolute) (write-char #\/ s))
               (dolist (x (rest dir))
                 (cond ((member x '(:back :up)) (write-string "../" s))
                       ((equal x "") (err))
                       ((stringp x) (write-string x s) (write-char #\/ s))
                       (t (err)))))
              (t (err)))
        (cond (name
               (unless (and (stringp name) (or (null type) (stringp type))) (err))
               (write-string name s)
               (when type (write-char #\. s) (write-string type s)))
              (t (unless (null type) (err))))))))

(defun %native-namestring (x windows-p)
  (when x
    (let ((p (pathname x)))
      (if windows-p
          (substitute #\\ #\/ (namestring p))
          (%native-unix-namestring p)))))

(defun %split-from-end (string separator max)
  ;; At most MAX pieces, separated from the end: "a.b.c" with max 2 is ("a.b" "c").
  (let ((list nil) (words 0) (end (length string)))
    (if (zerop end)
        nil
        (loop
          (let ((start (if (and max (>= words (1- max)))
                           nil
                           (position separator string :end end :from-end t))))
            (when (null start) (return (cons (subseq string 0 end) list)))
            (push (subseq string (1+ start) end) list)
            (incf words)
            (setf end start))))))

(defun %parse-native-unix-namestring (string)
  ;; As SBCL's SB-EXT:PARSE-NATIVE-NAMESTRING reads a Unix path: no wildcard
  ;; syntax, empty components dropped, "." kept, ".." as :UP, and the type is
  ;; what follows the last dot unless that dot starts the name (".bashrc" and
  ;; "a" have type NIL; "foo." has type "").
  (let* ((components (%split-from-end string #\/ nil))
         (absolute (and (plusp (length string)) (char= (char string 0) #\/)))
         (directory-only (and (plusp (length string))
                              (char= (char string (1- (length string))) #\/)))
         (filename (unless directory-only (car (last components))))
         (dirs (remove "" (if directory-only components (butlast components))
                       :test #'equal))
         (dirs (substitute :up ".." dirs :test #'equal)))
    (multiple-value-bind (name type)
        (cond ((or (null filename) (equal filename "")) (values nil nil))
              (t (let ((dot (position #\. filename :from-end t)))
                   (if (or (null dot) (zerop dot))
                       (values filename nil)
                       (values (subseq filename 0 dot) (subseq filename (1+ dot)))))))
      (make-pathname :host nil :device nil :version nil
                     :directory (cond (absolute (cons :absolute dirs))
                                      (dirs (cons :relative dirs))
                                      (t nil))
                     :name name :type type))))

(defun %parse-native-namestring (string windows-p)
  (when string
    (if windows-p
        (parse-namestring string)
        (%parse-native-unix-namestring string))))

(let ((pkg (find-package "DOTCL")))
  (when pkg
    (let ((ns (intern "NATIVE-NAMESTRING" pkg))
          (pns (intern "PARSE-NATIVE-NAMESTRING" pkg)))
      (setf (symbol-function ns)
            (lambda (pathname) (%native-namestring pathname (member :windows *features*))))
      (setf (documentation ns 'function)
            "Return the namestring of PATHNAME in the form the operating system
expects: with backslash separators on Windows (C:\\dir\\file.txt, and
\\\\server\\share\\... for UNC paths), and in Unix syntax elsewhere. NIL gives NIL.
NAMESTRING itself uses forward slashes on every OS.")
      (setf (symbol-function pns)
            (lambda (string) (%parse-native-namestring string (member :windows *features*))))
      (setf (documentation pns 'function)
            "Return the pathname for STRING, a namestring in the form the operating
system uses, as produced by NATIVE-NAMESTRING. On Windows both separators are
accepted. Elsewhere the string is read as a Unix path with no wildcard syntax:
empty directory components are dropped, \".\" is kept and \"..\" becomes :UP.
NIL gives NIL.")
      (export (list ns pns) pkg))))

;;; Signalled by LOAD (from the runtime) for a fasl another dotcl compiled.
(let ((pkg (find-package "DOTCL")))
  (when pkg
    (let ((name (intern "FASL-VERSION-MISMATCH" pkg))
          (pathname-reader (intern "FASL-VERSION-MISMATCH-PATHNAME" pkg))
          (built-by-reader (intern "FASL-VERSION-MISMATCH-BUILT-BY" pkg))
          (load-as-is (intern "LOAD-AS-IS" pkg)))
      (%register-class
       (%make-class name
                    (list (%find-or-forward-class 'simple-error))
                    (list (%slot-def-attrs (%make-slot-def '%fasl-pathname (list :pathname) nil)
                                           nil nil nil nil)
                          (%slot-def-attrs (%make-slot-def '%fasl-built-by (list :built-by) nil)
                                           nil nil nil nil))))
      (setf (symbol-function pathname-reader)
            (lambda (condition) (slot-value condition '%fasl-pathname)))
      (setf (symbol-function built-by-reader)
            (lambda (condition) (slot-value condition '%fasl-built-by)))
      (setf (symbol-function load-as-is)
            (lambda (&optional condition)
              (invoke-restart (find-restart load-as-is condition))))
      (setf (documentation name 'type)
            "Signalled (by ERROR) when LOAD is given a fasl that another dotcl compiled.
Restarts: LOAD-AS-IS and CONTINUE load it anyway; neither is offered when the fasl
needs a newer DotCL.Runtime than this one, which cannot load it at all.")
      (setf (documentation load-as-is 'function)
            "Invoke the LOAD-AS-IS restart: load a fasl another dotcl compiled as it is.")
      (export (list name pathname-reader built-by-reader load-as-is) pkg))))

;;; WITH-TIMEOUT: run a body for at most SECONDS, signalling TIMEOUT-ERROR in the
;;; calling thread when it takes longer. A guard thread waits on a semaphore for the
;;; time and then INTERRUPT-THREADs the caller, so the error is signalled where the
;;; caller is at its next wait or safepoint (a sleep, a lock, a loop) and the forms
;;; the body unwinds through run their cleanups. The body leaving first releases the
;;; semaphore, which ends the guard; an interrupt that was already queued by then
;;; finds the state changed and does nothing, so a timeout never fires after its
;;; body is over. The DOTCL functions are looked up when called: this file is read
;;; by a host that has no DOTCL package.
(defun %dotcl-function (name) (symbol-function (find-symbol name "DOTCL")))

(defun %call-with-timeout (seconds function)
  (unless (or (null seconds) (and (realp seconds) (>= seconds 0)))
    (error 'type-error :datum seconds :expected-type '(or null (real 0))))
  (if (null seconds)
      (funcall function)
      (let* ((condition-name (find-symbol "TIMEOUT-ERROR" "DOTCL"))
             (main (funcall (%dotcl-function "CURRENT-THREAD")))
             (lock (funcall (%dotcl-function "MAKE-LOCK")))
             (acquire (%dotcl-function "ACQUIRE-LOCK"))
             (release (%dotcl-function "RELEASE-LOCK"))
             (interrupt (%dotcl-function "INTERRUPT-THREAD"))
             (semaphore (funcall (%dotcl-function "MAKE-SEMAPHORE")))
             (state :armed))               ; :armed, then :firing and :fired, or :done
        (funcall (%dotcl-function "MAKE-THREAD")
                 (lambda ()
                   (unless (funcall (%dotcl-function "WAIT-ON-SEMAPHORE") semaphore :timeout seconds)
                     (let ((fire nil))
                       (funcall acquire lock)
                       (when (eq state :armed) (setq state :firing fire t))
                       (funcall release lock)
                       (when fire
                         (funcall interrupt main
                                  (lambda ()
                                    (let ((signal nil))
                                      (funcall acquire lock)
                                      (when (eq state :firing) (setq state :fired signal t))
                                      (funcall release lock)
                                      (when signal (error condition-name :seconds seconds)))))))))
                 :name "with-timeout")
        (unwind-protect (funcall function)
          (funcall acquire lock)
          (setq state :done)
          (funcall release lock)
          (funcall (%dotcl-function "SIGNAL-SEMAPHORE") semaphore)))))

(let ((pkg (find-package "DOTCL")))
  (when pkg
    (let ((name (intern "TIMEOUT-ERROR" pkg))
          (seconds-reader (intern "TIMEOUT-ERROR-SECONDS" pkg))
          (call (intern "CALL-WITH-TIMEOUT" pkg))
          (macro (intern "WITH-TIMEOUT" pkg)))
      (%register-class
       (%make-class name
                    (list (%find-or-forward-class 'error))
                    (list (%slot-def-attrs (%make-slot-def '%timeout-seconds (list :seconds) nil)
                                           nil nil nil nil))))
      (setf (symbol-function seconds-reader)
            (lambda (condition) (slot-value condition '%timeout-seconds)))
      (setf (symbol-function call) #'%call-with-timeout)
      (%register-macro-function-rt macro
        (lambda (form env) (declare (ignore env))
          (destructuring-bind ((seconds) &body body) (cdr form)
            (list call seconds (list* 'lambda nil body)))))
      (setf (documentation name 'type)
            "Signalled (by ERROR) in the thread that called WITH-TIMEOUT when its body ran longer than
the time allowed. TIMEOUT-ERROR-SECONDS is that time.")
      (setf (documentation call 'function)
            "(CALL-WITH-TIMEOUT SECONDS FUNCTION): call FUNCTION; when it has not returned after SECONDS
(a non-negative real) signal TIMEOUT-ERROR in this thread. SECONDS NIL means no limit.
The error comes at the thread's next wait or safepoint, and the forms FUNCTION unwinds
through run their cleanups. See WITH-TIMEOUT.")
      (setf (documentation macro 'function)
            "(WITH-TIMEOUT (SECONDS) BODY...): run BODY for at most SECONDS, then signal TIMEOUT-ERROR in
this thread. SECONDS NIL means no limit. Calls nest: the error of the one that expires first
is the one signalled. See CALL-WITH-TIMEOUT.")
      (export (list name seconds-reader call macro) pkg))))

;;; WITH-FLOAT-TRAPS-MASKED: floating-point arithmetic in dotcl never traps (an overflow is an
;;; infinity, 0/0.0 a NaN, as in .NET), so there is nothing to mask and the body just runs.
;;; It exists for the libraries that write the form around arithmetic that traps elsewhere.
(let ((pkg (find-package "DOTCL")))
  (when pkg
    (let ((macro (intern "WITH-FLOAT-TRAPS-MASKED" pkg)))
      (%register-macro-function-rt macro
        (lambda (form env) (declare (ignore env))
          (destructuring-bind ((&rest traps) &body body) (cdr form)
            (declare (ignore traps))
            (cons 'locally body))))
      (setf (documentation macro 'function)
            "(WITH-FLOAT-TRAPS-MASKED (TRAP...) BODY...): run BODY. The traps named (:OVERFLOW,
:INVALID, :DIVIDE-BY-ZERO, :INEXACT, ...) are not evaluated and nothing is done with them:
floating-point arithmetic in dotcl does not trap (an overflow is an infinity, 0.0/0.0 a NaN),
so there is nothing to mask. DECLARE forms at the start of BODY are allowed.")
      (export macro pkg))))

;;; Warned by LOAD for a fasl whose #+ / #- chose by a host feature that has another
;;; truth on this host than where it was compiled.
(let ((pkg (find-package "DOTCL")))
  (when pkg
    (let ((name (intern "FASL-HOST-MISMATCH" pkg))
          (pathname-reader (intern "FASL-HOST-MISMATCH-PATHNAME" pkg))
          (features-reader (intern "FASL-HOST-MISMATCH-FEATURES" pkg)))
      (%register-class
       (%make-class name
                    (list (%find-or-forward-class 'simple-warning))
                    (list (%slot-def-attrs (%make-slot-def '%fasl-pathname (list :pathname) nil)
                                           nil nil nil nil)
                          (%slot-def-attrs (%make-slot-def '%fasl-features (list :features) nil)
                                           nil nil nil nil))))
      (setf (symbol-function pathname-reader)
            (lambda (condition) (slot-value condition '%fasl-pathname)))
      (setf (symbol-function features-reader)
            (lambda (condition) (slot-value condition '%fasl-features)))
      (setf (documentation name 'type)
            "Warned (by WARN) when LOAD is given a fasl whose source chose definitions by a
host feature (#+x86-64, #+windows, ...) that is true or false differently on this host.
The fasl is loaded anyway. Bind DOTCL:*WARN-HOST-DEPENDENT-FASL* to NIL to silence it.")
      (export (list name pathname-reader features-reader) pkg))))

;;; ============================================================
;;; DRIBBLE
;;; ============================================================

;;; (dribble pathname) starts a transcript of what *STANDARD-OUTPUT* receives and
;;; *STANDARD-INPUT* delivers in PATHNAME (appended to); (dribble) ends it. State is the
;;; list (file saved-output saved-input).
(defvar *%dribble* nil)

(defun dribble (&optional pathname)
  (cond (pathname
         (when *%dribble*
           (error "Already dribbling to ~A" (ignore-errors (namestring (car *%dribble*)))))
         (let* ((file (open pathname :direction :output :if-exists :append
                                     :if-does-not-exist :create))
                (out *standard-output*)
                (in *standard-input*))
           (setq *%dribble* (list file out in))
           (setq *standard-output* (make-broadcast-stream out file))
           (setq *standard-input* (make-echo-stream in file))))
        (t
         (unless *%dribble*
           (error "Not currently dribbling"))
         (destructuring-bind (file out in) *%dribble*
           (setq *%dribble* nil)
           (setq *standard-output* out)
           (setq *standard-input* in)
           (close file))))
  nil)

;;; The SETF functions of the standard accessors (CLHS 5.1.2.9 leaves their existence to the
;;; implementation; SBCL and the others have them, and #'(setf car) and (fdefinition '(setf nth))
;;; are used by code that passes an accessor's setter around). Each is the SETF of the place.
(defun (setf car) (new-value list)
  (setf (car list) new-value))

(defun (setf cdr) (new-value list)
  (setf (cdr list) new-value))

(defun (setf caar) (new-value list)
  (setf (caar list) new-value))

(defun (setf cadr) (new-value list)
  (setf (cadr list) new-value))

(defun (setf cdar) (new-value list)
  (setf (cdar list) new-value))

(defun (setf cddr) (new-value list)
  (setf (cddr list) new-value))

(defun (setf caaar) (new-value list)
  (setf (caaar list) new-value))

(defun (setf caadr) (new-value list)
  (setf (caadr list) new-value))

(defun (setf cadar) (new-value list)
  (setf (cadar list) new-value))

(defun (setf caddr) (new-value list)
  (setf (caddr list) new-value))

(defun (setf cdaar) (new-value list)
  (setf (cdaar list) new-value))

(defun (setf cdadr) (new-value list)
  (setf (cdadr list) new-value))

(defun (setf cddar) (new-value list)
  (setf (cddar list) new-value))

(defun (setf cdddr) (new-value list)
  (setf (cdddr list) new-value))

(defun (setf caaaar) (new-value list)
  (setf (caaaar list) new-value))

(defun (setf caaadr) (new-value list)
  (setf (caaadr list) new-value))

(defun (setf caadar) (new-value list)
  (setf (caadar list) new-value))

(defun (setf caaddr) (new-value list)
  (setf (caaddr list) new-value))

(defun (setf cadaar) (new-value list)
  (setf (cadaar list) new-value))

(defun (setf cadadr) (new-value list)
  (setf (cadadr list) new-value))

(defun (setf caddar) (new-value list)
  (setf (caddar list) new-value))

(defun (setf cadddr) (new-value list)
  (setf (cadddr list) new-value))

(defun (setf cdaaar) (new-value list)
  (setf (cdaaar list) new-value))

(defun (setf cdaadr) (new-value list)
  (setf (cdaadr list) new-value))

(defun (setf cdadar) (new-value list)
  (setf (cdadar list) new-value))

(defun (setf cdaddr) (new-value list)
  (setf (cdaddr list) new-value))

(defun (setf cddaar) (new-value list)
  (setf (cddaar list) new-value))

(defun (setf cddadr) (new-value list)
  (setf (cddadr list) new-value))

(defun (setf cdddar) (new-value list)
  (setf (cdddar list) new-value))

(defun (setf cddddr) (new-value list)
  (setf (cddddr list) new-value))

(defun (setf first) (new-value list)
  (setf (first list) new-value))

(defun (setf second) (new-value list)
  (setf (second list) new-value))

(defun (setf third) (new-value list)
  (setf (third list) new-value))

(defun (setf fourth) (new-value list)
  (setf (fourth list) new-value))

(defun (setf fifth) (new-value list)
  (setf (fifth list) new-value))

(defun (setf sixth) (new-value list)
  (setf (sixth list) new-value))

(defun (setf seventh) (new-value list)
  (setf (seventh list) new-value))

(defun (setf eighth) (new-value list)
  (setf (eighth list) new-value))

(defun (setf ninth) (new-value list)
  (setf (ninth list) new-value))

(defun (setf tenth) (new-value list)
  (setf (tenth list) new-value))

(defun (setf rest) (new-value list)
  (setf (rest list) new-value))

(defun (setf nth) (new-value n list)
  (setf (nth n list) new-value))

(defun (setf elt) (new-value sequence index)
  (setf (elt sequence index) new-value))

(defun (setf char) (new-value string index)
  (setf (char string index) new-value))

(defun (setf schar) (new-value string index)
  (setf (schar string index) new-value))

(defun (setf gethash) (new-value key hash-table &optional default)
  (declare (ignore default))
  (setf (gethash key hash-table) new-value))

(defun (setf fill-pointer) (new-value vector)
  (setf (fill-pointer vector) new-value))

(defun (setf subseq) (new-value sequence start &optional end)
  (setf (subseq sequence start end) new-value))

(defun (setf row-major-aref) (new-value array index)
  (setf (row-major-aref array index) new-value))

(defun (setf macro-function) (new-value name &optional environment)
  (declare (ignore environment))
  (setf (macro-function name) new-value))

(defun (setf compiler-macro-function) (new-value name &optional environment)
  (declare (ignore environment))
  (setf (compiler-macro-function name) new-value))

(defun (setf readtable-case) (new-value readtable)
  (setf (readtable-case readtable) new-value))

(defun (setf logical-pathname-translations) (new-value host)
  (setf (logical-pathname-translations host) new-value))

;;; --- INSPECT -------------------------------------------------------------
;;; An interactive inspector in the style of SBCL's: it prints what the object is and its
;;; numbered components, then reads commands from *QUERY-IO*: a number descends into that
;;; component, U goes back up, E / :E evaluates a form (or the next line), Q / :Q leaves.

(defun %inspect-components (object)
  "(values description components) for OBJECT: COMPONENTS is a list of (label . value)."
  (typecase object
    (null (values "The object is NIL." nil))
    (cons
     (if (and (listp (cdr object)) (ignore-errors (list-length object)))
         (values (format nil "The object is a proper list of length ~D." (length object))
                 (loop for x in object for i from 0 collect (cons nil x)))
         (values "The object is a CONS."
                 (list (cons "CAR" (car object)) (cons "CDR" (cdr object))))))
    (symbol
     (values (format nil "The object is a SYMBOL.")
             (list (cons "Name" (symbol-name object))
                   (cons "Package" (symbol-package object))
                   (cons "Value" (if (boundp object) (symbol-value object) '%unbound))
                   (cons "Function" (if (fboundp object) (fdefinition object) '%unbound))
                   (cons "Plist" (symbol-plist object)))))
    (string
     (values (format nil "The object is a STRING of length ~D." (length object)) nil))
    (vector
     (values (format nil "The object is a VECTOR of length ~D." (length object))
             (loop for x across object for i from 0 below 200 collect (cons nil x))))
    (hash-table
     (values (format nil "The object is a HASH-TABLE (~A, ~D entries)."
                     (hash-table-test object) (hash-table-count object))
             (let ((parts nil) (n 0))
               (maphash (lambda (k v)
                          (when (< n 100)
                            (push (cons (format nil "~S" k) v) parts) (incf n)))
                        object)
               (nreverse parts))))
    (function
     (values (format nil "The object is a FUNCTION.")
             (list (cons "Lambda-list" (%describe-call "FUNCTION-LAMBDA-LIST" "DOTCL" object)))))
    (t
     (let ((slots (and (or (typep object 'structure-object) (typep object 'standard-object))
                       (%describe-call "CLASS-SLOTS" "DOTCL-MOP" (class-of object)))))
       (if slots
           (values (format nil "The object is ~A of type ~S."
                           (if (typep object 'structure-object) "a STRUCTURE-OBJECT" "an INSTANCE")
                           (class-name (class-of object)))
                   (loop for s in slots
                         for name = (%describe-call "SLOT-DEFINITION-NAME" "DOTCL-MOP" s)
                         collect (cons (string name)
                                       (if (slot-boundp object name) (slot-value object name) '%unbound))))
           (values (format nil "The object is a ~A: ~S" (%describe-type-name object) object) nil))))))

(defun %inspect-show (object stream)
  (multiple-value-bind (description components) (%inspect-components object)
    (format stream "~%~A~%" description)
    (loop for (label . value) in components
          for i from 0
          do (let ((text (if (eq value '%unbound) "unbound" (%describe-value-string value))))
               (if label
                   (format stream "~D. ~A: ~A~%" i label text)
                   (format stream "~D. ~A~%" i text))))
    components))

(defun %inspect (object)
  (let* ((in *query-io*) (out *standard-output*) (stack nil) (current object)
         (components (%inspect-show current out)))
    (loop
      (format out "> ") (finish-output out)
      (let ((line (read-line in nil nil)))
        (when (null line) (terpri out) (return))
        (let* ((text (string-trim " 	" line))
               (command (if (and (plusp (length text)) (char= (char text 0) #\:)) (subseq text 1) text))
               (word (string-downcase (subseq command 0 (or (position #\Space command) (length command)))))
               (rest (string-trim " " (subseq command (length word)))))
          (cond ((zerop (length text)))
                ((member word '("q" "quit") :test #'string=) (return))
                ((member word '("u" "up") :test #'string=)
                 (if stack
                     (progn (setq current (pop stack)) (setq components (%inspect-show current out)))
                     (format out "Already at the top.~%")))
                ((member word '("e" "eval") :test #'string=)
                 (let ((form (if (plusp (length rest)) (read-from-string rest) (read in))))
                   (handler-case (format out "~{~S~^~%~}~%" (multiple-value-list (eval form)))
                     (error (e) (format out "Error: ~A~%" e)))))
                ((every #'digit-char-p text)
                 (let ((n (parse-integer text)))
                   (if (< n (length components))
                       (let ((value (cdr (nth n components))))
                         (unless (eq value '%unbound)
                           (push current stack)
                           (setq current value)
                           (setq components (%inspect-show current out))))
                       (format out "No component ~D.~%" n))))
                (t (format out "Unknown command: ~A (a number, U, E form, Q)~%" text))))))
    object))
