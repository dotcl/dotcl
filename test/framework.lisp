;;; framework.lisp: Lightweight deftest framework
;;;
;;; Loaded by the dotcl-specific test harnesses before their test bodies:
;;;   test/regression/run.lisp   (make test-regression)
;;;   test/mop-protocol.lisp     (make test-mop)

;;; The printed text of OBJECT on one line, for tests that search it for a
;;; sequence of tokens (the SIL of a function, say). Under *PRINT-PRETTY* a
;;; long list is broken at the right margin, and a line break can fall between
;;; any two tokens.
(defun %flat-text (object)
  (let ((*print-pretty* nil)) (princ-to-string object)))

(defvar *test-count* 0)
(defvar *pass-count* 0)
(defvar *fail-count* 0)
(defvar *fail-names* nil)

;;; Bound to NIL around a test whose subject IS the unhandled path -- one that
;;; needs *DEBUGGER-HOOK* to run, which cannot happen while an outer handler is
;;; in scope. Such a test keeps the old hazard (an unexpected error in it takes
;;; the run down), and that is inherent: it is asking what happens when nothing
;;; handles the condition.
(defvar *deftest-contain-errors* t)

;;; A reporting hook, like the script's: binding it must not send the runtime's
;;; unhandled errors to the debugger where a script run unwinds them.
(defvar *deftest-debugger-hook*
  (dotnet:static "DotCL.ConditionSystem" "ReportingDebuggerHook"
                 (lambda (condition hook)
                   (declare (ignore hook))
                   (throw '%deftest-debugger (list condition)))))

;;; A test records its outcome; it never takes the run down with it.
;;;
;;; A value mismatch was always recorded and the run continued. An ERROR was
;;; not: it propagated out of the form, out of the LOAD, and out of the whole
;;; run, so every test after it silently did not run and no FAIL line named the
;;; one that did it -- the output was a debugger banner and nothing else. That
;;; asymmetry cost this project time twice in one night, once in each suite.
;;;
;;; The handler covers the FORM only, not the comparison or the printing, so a
;;; bug in the harness still surfaces as a harness bug rather than as a test
;;; failure. ERROR and not CONDITION: a WARNING must stay a warning, and a
;;; non-error condition signalled with SIGNAL does not unwind anything anyway.
;;; A non-ERROR condition that still reaches the debugger (INTERACTIVE-INTERRUPT)
;;; is taken by *DEFTEST-DEBUGGER-HOOK*; the script's hook would exit.
;;;
;;; Tests that expect an error are unaffected -- every one of them wraps the
;;; error INSIDE the form (HANDLER-CASE, HANDLER-BIND, SIGNALS-ERROR and the
;;; file-local helpers), so the handler here never sees it.
;;;
;;; HANDLER-CASE unwinds, so an UNWIND-PROTECT inside the form still runs, and
;;; the paired top-level SETFs that several files bracket themselves with are
;;; now more likely to be restored, not less: the old behaviour could leave
;;; global state set and then skip the very tests that would have noticed.
(setf (fdefinition '%run-test-form)
 (lambda (thunk)
  (if *deftest-contain-errors*
      (let ((cond nil) (result nil))
        (let ((caught
                (catch '%deftest-debugger
                  (handler-case
                      (let ((*debugger-hook* *deftest-debugger-hook*))
                        (setq result (funcall thunk))
                        nil)
                    (error (c) (setq cond c) nil)))))
          (when caught (setq cond (car caught))))
        (values result cond))
      (values (funcall thunk) nil))))

;;; The names in ASDF's set of immutable systems, sorted; NIL before ASDF is
;;; loaded. An immutable system is answered from the image and never looked up
;;; again, so one left behind changes what every later ASDF test sees.
(defun %asdf-immutable-system-names ()
  (let* ((pkg (find-package "ASDF"))
         (sym (and pkg (find-symbol "*IMMUTABLE-SYSTEMS*" pkg)))
         (table (and sym (boundp sym) (symbol-value sym)))
         (names nil))
    (when (hash-table-p table)
      (maphash (lambda (k v) (declare (ignore v)) (push k names)) table))
    (sort names #'string<)))

(defmacro with-asdf-immutable-systems-restored (&body body)
  "Run BODY, then put ASDF's set of immutable systems back as it was."
  (let ((saved (gensym "SAVED")))
    `(let ((,saved (%asdf-immutable-system-names)))
       (unwind-protect (progn ,@body)
         (%restore-asdf-immutable-systems ,saved)))))

(defun %restore-asdf-immutable-systems (names)
  (let* ((pkg (find-package "ASDF"))
         (sym (and pkg (find-symbol "*IMMUTABLE-SYSTEMS*" pkg))))
    (when sym
      (setf (symbol-value sym)
            (when names
              (let ((table (make-hash-table :test 'equal)))
                (dolist (n names table) (setf (gethash n table) t))))))))

(defvar *asdf-immutable-systems-seen* nil)

;;; True, after printing what changed, when the set differs from the last look.
;;; A test that leaves it changed (or runs after top-level code that did) fails.
(defun %asdf-immutable-systems-changed-p ()
  (let ((now (%asdf-immutable-system-names)))
    (unless (equal now *asdf-immutable-systems-seen*)
      (print (list "ASDF::*IMMUTABLE-SYSTEMS*" 'FROM *asdf-immutable-systems-seen*
                   'TO now 'IN (and *load-truename* (file-namestring *load-truename*))))
      (setq *asdf-immutable-systems-seen* now)
      t)))

;;; Wall-clock per test, when DOTCL_TEST_TIMING names a file: each DEFTEST records the
;;; time since the previous one ended (so the top-level work between tests, a file's setup, is
;;; charged to the next test of that file), and the table is written as tab-separated
;;; "milliseconds, file, test" lines when the summary prints.
(defvar *test-timing-file* (dotcl:getenv "DOTCL_TEST_TIMING"))
(defvar *test-timing-records* nil)
(defvar *test-timing-last* (get-internal-real-time))

(defun %test-timing-note (name)
  (let* ((now (get-internal-real-time))
         (ms (round (* 1000 (- now *test-timing-last*)) internal-time-units-per-second)))
    (push (list ms (and *load-truename* (file-namestring *load-truename*)) name) *test-timing-records*)
    (setq *test-timing-last* (get-internal-real-time))))

(defun %test-timing-dump ()
  (when (and *test-timing-file* *test-timing-records*)
    (with-open-file (o *test-timing-file* :direction :output :if-exists :supersede)
      (dolist (r (reverse *test-timing-records*))
        (format o "~D~C~A~C~A~%" (first r) #\Tab (second r) #\Tab (third r))))))

(setf (fdefinition '%run-deftest)
 (lambda (name thunk expected)
  (incf *test-count*)
  (let ((leaked (%asdf-immutable-systems-changed-p)))
    (multiple-value-bind (result cond) (%run-test-form thunk)
      ;; An interrupt request that nobody took would be delivered at the next safepoint of
      ;; whatever runs next, outside any test: the run then ends with INTERACTIVE-INTERRUPT and
      ;; no test name (gate 659 and 673). Drop it here and say which test left it.
      (when (dotnet:static "DotCL.ConditionSystem" "DiscardInterrupt")
        (format t "~&NOTE: test ~S left an interrupt request pending; discarded~%" name))
      (when (%asdf-immutable-systems-changed-p) (setq leaked t))
      (when *test-timing-file* (%test-timing-note name))
      (cond (cond
             (incf *fail-count*)
             (push name *fail-names*)
             (print (list 'FAIL name))
             (print (list 'EXPECTED expected))
             (print (list 'ERROR (type-of cond) (princ-to-string cond))))
            ((and (equal result expected) (not leaked))
             (incf *pass-count*))
            (leaked
             (incf *fail-count*)
             (push name *fail-names*)
             (print (list 'FAIL name 'LEFT "ASDF::*IMMUTABLE-SYSTEMS*" 'CHANGED)))
            (t
             (incf *fail-count*)
             (push name *fail-names*)
             (print (list 'FAIL name))
             (print (list 'EXPECTED expected))
             (print (list 'GOT result))))))))

;;; The expansion is kept to one call: it is compiled once per test, thousands
;;; of times a run. The two functions above are anonymous so that they leave no
;;; frame in the backtraces the tests look at, in every mode.
(defmacro deftest (name form &rest expected)
  `(%run-deftest ',name (lambda () (multiple-value-list ,form)) '(,@expected)))

;;; Some tests assert a COMPILER behaviour rather than a language behaviour: a
;;; compile-time warning, a compile-time type error, the IL size limit, or the
;;; refusal to generate code. The tree-walk interpreter does none of those
;;; things, it has no compile phase to diagnose from, so on those forms its
;;; answer is legitimately different, not wrong. Mark such tests with this so
;;; the suite can also be run as a gate on the emit-free evaluator:
;;;
;;;   dotnet run ... -- --asm compiler/cil-out.sil \
;;;     --eval '(setq dotcl:*evaluator-mode* :interpret)' test/regression/run.lisp
;;;
;;; Skipping is the point: a compile-time-diagnostic test left in place under
;;; :interpret either fails, or, worse, for the ones asserting that a real type
;;; declaration stays QUIET, passes vacuously, because nothing was analysed.
;;; The predicate matches Runtime.UseInterpreter (by symbol name, so 'INTERPRET
;;; and :INTERPRET both count).
;;; Two ways to end up without a compiler, and both must skip:
;;;   * *EVALUATOR-MODE* is :INTERPRET on an ordinary build
;;;   * the build has no Reflection.Emit at all (netstandard2.0 / wasm /
;;;     -p:DotclNoEmit=true). There *EVALUATOR-MODE* still reads :COMPILE,
;;;     nothing rebinds it, so testing it alone let every compile-time test run
;;;     on the one build that can never satisfy them. :DOTCL-EMIT is the feature
;;;     that answers the question directly.
;;; True when the image compiles what it runs. The consing assertions and the
;;; measurements that feed them are statements about emitted code, so both are
;;; skipped in the tree-walk and emit-free builds -- a measurement loop left
;;; running there is thousands of interpreted iterations for a number nobody
;;; looks at.
;;; True when *EVALUATOR-MODE* is :INTERPRET on a build that has an emitter:
;;; the tree-walk mode of `make test-regression-interp'. It is false on the
;;; emit-free build, where *EVALUATOR-MODE* still reads :COMPILE.
(defun interpret-mode-p ()
  (and (symbolp dotcl:*evaluator-mode*)
       (string= (symbol-name dotcl:*evaluator-mode*) "INTERPRET")
       t))

(defun compiled-mode-p ()
  (not (or (interpret-mode-p)
           (not (find :dotcl-emit *features*)))))

(defmacro deftest-compiled-only (name form &rest expected)
  `(when (compiled-mode-p)
     (deftest ,name ,form ,@expected)))

;;; True when the image has an emitter at all, whatever *EVALUATOR-MODE* says.
;;; The distinction from COMPILED-MODE-P matters for the tests that read back
;;; emitted code with DOTCL:FUNCTION-SIL: DEFUN goes through the compiler even
;;; under :INTERPRET (only the surrounding EVAL is a tree walk), so the SIL is
;;; there and those assertions still mean something. On an emit-free build
;;; nothing is emitted, FUNCTION-SIL answers NIL, and every count taken from it
;;; is 0 -- which makes "this instruction is gone" pass for the wrong reason and
;;; "this slot is native" fail for the wrong reason.
(defun emitting-mode-p ()
  (and (find :dotcl-emit *features*) t))

(defmacro deftest-emitting-only (name form &rest expected)
  `(when (emitting-mode-p)
     (deftest ,name ,form ,@expected)))

;;; Runs THUNK on a new thread with a BYTES stack and returns its value. For
;;; tests that recurse until the stack runs out: the check that turns that into
;;; a STORAGE-CONDITION is the same on any stack, and exhausting (then
;;; unwinding) the 256 MB of the main thread takes seconds where 16 MB takes
;;; milliseconds. Specials are not inherited by the new thread.
(defun call-on-small-stack (thunk &optional (bytes (* 16 1024 1024)))
  (let* ((result :thread-did-not-finish)
         (thread (dotnet:new "System.Threading.Thread"
                             (dotnet:make-delegate "System.Threading.ThreadStart"
                                                   (lambda () (setq result (funcall thunk))))
                             bytes)))
    (dotnet:invoke thread "Start")
    (dotnet:invoke thread "Join")
    result))

(defun min-allocated-bytes (thunk &optional (n 5))
  (let ((best nil))
    (dotimes (i n best)
      (let ((a0 (dotnet:static "System.GC" "GetAllocatedBytesForCurrentThread")))
        (funcall thunk)
        (let ((d (- (dotnet:static "System.GC" "GetAllocatedBytesForCurrentThread") a0)))
          (when (or (null best) (< d best)) (setq best d)))))))

;;; Like MIN-ALLOCATED-BYTES, and when the smallest of the N measurements reaches 100000 bytes (what the
;;; allocation tests treat as "allocates") the whole list goes to stderr, so a failure in CI shows the bytes.
(defun min-allocated-bytes-logged (thunk &optional (n 3))
  (let ((samples nil) (best nil))
    (dotimes (i n)
      (let ((a0 (dotnet:static "System.GC" "GetAllocatedBytesForCurrentThread")))
        (funcall thunk)
        (let ((d (- (dotnet:static "System.GC" "GetAllocatedBytesForCurrentThread") a0)))
          (push d samples)
          (when (or (null best) (< d best)) (setq best d)))))
    (when (>= best 100000)
      (format *error-output* "~&ALLOC-SAMPLES ~S~%" (reverse samples))
      (finish-output *error-output*))
    best))


;;; A test whose subject is a runtime (C#) function and whose cost is large.
;;;
;;; Running such a test in every evaluator mode buys nothing: the function, its
;;; frame size and the 256 MB stack it runs on are the same in all of them, so
;;; the size that makes the test meaningful is the same too. Saying it three
;;; times costs minutes and adds no coverage.
;;;
;;; Distinct from DEFTEST-COMPILED-ONLY, which skips the other modes because the
;;; assertion is about emitted code and cannot hold there. Here it would hold --
;;; it just takes minutes to hold again.
;;;
;;; Only for the expensive assertion. The cheap ones in the same file stay in
;;; every mode, where they cost nothing and catch mode-specific surprises.
(defmacro deftest-runtime-once (name form &rest expected)
  `(when (compiled-mode-p)
     (deftest ,name ,form ,@expected)))

;;; --- Smaller loop counts on the emit-free build ---
;;;
;;; On an emit-free build even LOAD goes through the tree-walk interpreter, so a
;;; loop written in a test file runs interpreted, tens of thousands of times
;;; slower than in the other two runs. A count chosen for what it shows in
;;; compiled code (a million tail calls that must not grow the stack there) can
;;; therefore cost a minute on that build while showing nothing more than a far
;;; smaller count would.
;;;
;;; (EMIT-FREE-SCALE FULL REDUCED) answers FULL when the image has an emitter and
;;; REDUCED on an emit-free build. Use it only where the large count means
;;; something in compiled code and the reduced one still reaches everything the
;;; test is about when interpreted (say, values past the Fixnum cache). A count
;;; that means nothing in any mode is simply made smaller everywhere instead,
;;; and a count that provokes a race or proves constant stack is left alone.
;;;
;;; Like the file skips above, this is an economy, so it is counted:
;;; EMIT-FREE-SCALE-SUMMARY prints how many times the reduced count was chosen.
;;; Outside the emit-free build that number must read 0.

(defvar *emit-free-scale-reduced* 0)

(defun emit-free-scale (full reduced)
  (if (emitting-mode-p)
      full
      (progn (incf *emit-free-scale-reduced*) reduced)))

(defun emit-free-scale-summary ()
  (print (list 'EMIT-FREE-SCALE
               (if (emitting-mode-p) 'EMITTING 'EMIT-FREE)
               'REDUCED *emit-free-scale-reduced*))
  t)
;;; --- Files skipped in the interpret mode ---
;;;
;;; The regression suite runs three times: compiled, with *EVALUATOR-MODE*
;;; :INTERPRET, and on an emit-free build. The interpret mode starts from the
;;; same --asm image as the compiled run and LOAD still compiles each top-level
;;; form there; only an explicit EVAL reaches the tree-walk interpreter. A file
;;; whose subject does not depend on the evaluator (a runtime (C#) function, a
;;; child process, a compiler optimisation, or a file that binds
;;; *EVALUATOR-MODE* and runs both evaluators itself) therefore repeats the
;;; compiled run there and adds no coverage.
;;;
;;; LOAD-SKIP-UNDER-INTERP loads such a file in every mode except the interpret
;;; mode (INTERPRET-MODE-P). The emit-free build still loads it: that run is
;;; also the only one that starts the suite from --core dotcl.core on a
;;; DotclNoEmit build, and a file that does not care about the evaluator can
;;; still fail there for that reason.
;;;
;;; Three different reasons to skip, kept apart on purpose:
;;;   * DEFTEST-COMPILED-ONLY / DEFTEST-EMITTING-ONLY: the assertion does not
;;;     hold in the other modes (it is about emitted code).
;;;   * (WHEN (FIND :DOTCL-EMIT *FEATURES*) (LOAD ...)) in run.lisp: the file
;;;     cannot run at all without an emitter.
;;;   * LOAD-SKIP-UNDER-INTERP (this) and DEFTEST-RUNTIME-ONCE: the assertions
;;;     would hold, running them again only costs time.
;;; Only the last kind is an economy, and it stays countable so that it can be
;;; undone file by file.
;;;
;;; A skip must not be silent. SKIP-UNDER-INTERP-SUMMARY prints, at the end of
;;; every run, how many marked files were loaded and how many were skipped;
;;; outside the interpret mode the skipped count is printed too, and must read
;;; 0. For a skipped file the number of tests is estimated from its source: the
;;; DEFTEST and DEFTEST-EMITTING-ONLY forms in it. The estimate misses tests
;;; that a file makes with its own macro or a loop, and counts a DEFTEST
;;; written inside a string, so the other runs print the exact number of tests
;;; the marked files ran next to the same estimate, and the gap can be seen.

(defvar *skip-under-interp-loaded-files* 0)
(defvar *skip-under-interp-loaded-tests* 0)
(defvar *skip-under-interp-loaded-source-tests* 0)
(defvar *skip-under-interp-skipped-files* 0)
(defvar *skip-under-interp-skipped-source-tests* 0)

;;; Count the DEFTEST forms in the text of PATH that would run in the current
;;; mode. A scan of the text, line by line, not a READ: reading would need the
;;; file's own packages and reader macros, which exist only once it has been
;;; loaded. It also has to stay cheap on the emit-free build, where this
;;; function itself is interpreted, so the per-character work is left to
;;; SEARCH. A ";" ends the line for this purpose, even inside a string, which
;;; can only make the estimate smaller.
(defun %deftest-delimiter-p (text index)
  (or (>= index (length text))
      (member (char text index) '(#\Space #\Tab #\Return #\())))

(defun %count-deftests-in-line (line emitting)
  (let* ((semi (position #\; line))
         (code (if semi (subseq line 0 semi) line))
         (count 0)
         (start 0))
    (loop
      (let ((hit (search "(deftest" code :start2 start :test #'char-equal)))
        (when (null hit) (return count))
        (let ((after (+ hit 8)))
          (cond ((%deftest-delimiter-p code after)
                 (incf count))
                ((and emitting
                      (let ((tail "-emitting-only"))
                        (and (<= (+ after (length tail)) (length code))
                             (string-equal tail code
                                           :start2 after
                                           :end2 (+ after (length tail)))
                             (%deftest-delimiter-p
                              code (+ after (length tail))))))
                 (incf count)))
          (setq start after))))))

(defun %count-source-deftests (path)
  (let ((emitting (emitting-mode-p))
        (count 0))
    (with-open-file (in path :direction :input)
      (loop
        (let ((line (read-line in nil nil)))
          (when (null line) (return count))
          (incf count (%count-deftests-in-line line emitting)))))))

(defparameter *interp-still-skipped* '("typed-entry.lisp")
  "Files that stay out of the interpreter run even when DOTCL_INTERP_UNSKIP=1: their assertions are
   about typed entries, which an interpreted DEFUN never has.")

(defun %interp-unskip-p (path)
  "True in the interpreter run of the full CI job (DOTCL_INTERP_UNSKIP=1): the files LOAD-SKIP-UNDER-INTERP
   would leave out are loaded, but for those in *INTERP-STILL-SKIPPED*."
  (let ((v (dotcl:getenv "DOTCL_INTERP_UNSKIP")))
    (and v (string= v "1")
         (not (member (file-namestring path) *interp-still-skipped* :test #'string=)))))

(defun load-skip-under-interp (path &key (unskip t))
  (if (and (interpret-mode-p) (not (and unskip (%interp-unskip-p path))))
      (progn
        (incf *skip-under-interp-skipped-files*)
        (incf *skip-under-interp-skipped-source-tests*
              (%count-source-deftests path)))
      (let ((before *test-count*))
        (load path)
        (incf *skip-under-interp-loaded-files*)
        (incf *skip-under-interp-loaded-tests* (- *test-count* before))
        (incf *skip-under-interp-loaded-source-tests*
              (%count-source-deftests path))))
  t)

(defun skip-under-interp-summary ()
  (if (interpret-mode-p)
      (print (list 'SKIP-UNDER-INTERP 'INTERPRET-MODE
                   'SKIPPED-FILES *skip-under-interp-skipped-files*
                   'DEFTESTS-IN-SOURCE *skip-under-interp-skipped-source-tests*
                   'LOADED-FILES *skip-under-interp-loaded-files*))
      (print (list 'SKIP-UNDER-INTERP 'NOT-INTERPRET-MODE
                   'LOADED-FILES *skip-under-interp-loaded-files*
                   'TESTS-RUN *skip-under-interp-loaded-tests*
                   'DEFTESTS-IN-SOURCE *skip-under-interp-loaded-source-tests*
                   'SKIPPED-FILES *skip-under-interp-skipped-files*)))
  t)
(defmacro do-tests-summary ()
  '(progn
     (%test-timing-dump)
     (print (list *pass-count* 'PASSED *fail-count* 'FAILED
                  'OF *test-count* 'TOTAL))
     (cond ((> *fail-count* 0) (print (list 'FAILED-TESTS *fail-names*)))
           ;; A run that registered no test is not a pass: every file skipped, an empty list of
           ;; files, a load that stopped early.
           ((= *test-count* 0) (print 'NO-TESTS-RAN))
           (t (print 'ALL-TESTS-PASSED)))))

(defun tests-exit-code (&key allow-none)
  "The exit status of a test run: 1 when a test failed, 1 when no test ran at all (unless ALLOW-NONE:
   a run in a mode that skips the files it was given on purpose, such as the interpreter on files of
   compiled-only tests), else 0."
  (cond ((> *fail-count* 0) 1)
        ((and (= *test-count* 0) (not allow-none)) 1)
        (t 0)))

;;; --- Scratch files: one temp directory per test process ---
;;;
;;; The system temp directory is shared by every worktree on the machine, so a
;;; fixed name under it (say dotcl-packed-r2r/) is shared too: two worktrees
;;; running the suite at once overwrite each other's fixtures, or fail to copy
;;; onto a DLL the other run's child still has open. That failure names a test,
;;; a file and a line, and reads exactly like a real regression.
;;;
;;; Tests put scratch files under REGRESSION-TEMP-DIR instead of the system
;;; temp directory. It is created once per process, named after the process ID
;;; plus a random part, so no two runs share it whatever the tests call their
;;; files inside it. CLEANUP-REGRESSION-TEMP-DIR deletes it at the end of the
;;; run. A run that dies first, or a file still locked at that point, leaves it
;;; behind; the next run removes any such directory whose process is gone.
;;;
;;; The value has the shape the old call sites used for the temp directory:
;;; forward slashes and no trailing slash, so it drops in where
;;; (or (dotcl:getenv "TMPDIR") (dotcl:getenv "TEMP") "/tmp") used to be.

(defvar *regression-temp-dir* nil)

(defun %regression-temp-base ()
  (string-right-trim "/" (substitute #\/ (code-char 92)
                                     (dotnet:static "System.IO.Path" "GetTempPath"))))

(defun %regression-temp-owner-alive-p (name)
  "NAME is dotcl-regress-<pid>-<random>. True unless that process is known gone.
A name that does not parse is treated as alive, so it is never deleted."
  (let* ((start (length "dotcl-regress-"))
         (end (position #\- name :start start))
         (pid (and end (ignore-errors (parse-integer name :start start :end end)))))
    (or (null pid)
        (and (ignore-errors
              (dotnet:static "System.Diagnostics.Process" "GetProcessById" pid))
             t))))

(defun %reap-regression-temp-dirs (base)
  "Delete the per-process directories of runs that are no longer alive."
  (let ((dirs (ignore-errors
               (dotnet:static "System.IO.Directory" "GetDirectories" base
                              "dotcl-regress-*"))))
    (when dirs
      (dotimes (i (dotnet:invoke dirs "Length"))
        (let* ((dir (dotnet:invoke dirs "GetValue" i))
               (name (dotnet:static "System.IO.Path" "GetFileName" dir)))
          (unless (%regression-temp-owner-alive-p name)
            (ignore-errors
             (dotnet:static "System.IO.Directory" "Delete" dir t))))))))

(defun regression-temp-dir ()
  "This process's own scratch directory: forward slashes, no trailing slash."
  (or *regression-temp-dir*
      (let* ((base (%regression-temp-base))
             (dir (format nil "~a/dotcl-regress-~d-~a" base
                          (dotnet:static "System.Environment" "ProcessId")
                          (subseq (dotnet:invoke (dotnet:static "System.Guid" "NewGuid")
                                                 "ToString" "N")
                                  0 12))))
        (%reap-regression-temp-dirs base)
        (ensure-directories-exist (concatenate 'string dir "/"))
        (setf *regression-temp-dir* dir))))

(defun regression-temp-dir/ ()
  "REGRESSION-TEMP-DIR with a trailing slash. MERGE-PATHNAMES of a file name
with the slashless form lands the file in the PARENT directory (the shared
system temp dir), where concurrent runs from other trees overwrite each other's
files; use this one when merging a name into the directory."
  (concatenate 'string (regression-temp-dir) "/"))

(defun regression-temp-file (name)
  "NAME inside this process's scratch directory, as a string."
  (concatenate 'string (regression-temp-dir) "/" name))

(defun cleanup-regression-temp-dir ()
  "Delete this process's scratch directory, if one was made. Best effort."
  (when *regression-temp-dir*
    (ignore-errors
     (dotnet:static "System.IO.Directory" "Delete" *regression-temp-dir* t))
    (setf *regression-temp-dir* nil)))

;;; Files the run itself leaves in the working directory. On Windows a fasl that
;;; was loaded cannot be deleted until the process exits, so a test that compiles
;;; into the tree (rather than REGRESSION-TEMP-FILE) leaves a "*.in-use-*" file
;;; behind for good. The snapshot is taken when the framework loads; the last
;;; test of the run compares against it.
(defun tree-leftovers ()
  (sort (mapcar #'file-namestring
                (append (directory "*.in-use-*") (directory "*-tmp.*")))
        #'string<))

(defvar *tree-leftovers-before* (tree-leftovers))

;;; ansi-test compatibility helpers
(defun notnot (x) (not (not x)))
(defun eqt (x y) (notnot (eq x y)))
(defun eqlt (x y) (notnot (eql x y)))
(defun equalt (x y) (notnot (equal x y)))

;;; signals-error: returns T if form signals a condition of the given type
(defmacro signals-error (form condition-type)
  (let ((c (gensym "C")))
    `(handler-case (progn ,form nil)
       (,condition-type (,c) t))))

;;; --- Allocation measurement, for the consing assertions ---
;;;
;;; Element 4 of DOTCL:GC-STATS is a process-wide monotonic count of bytes
;;; allocated, so anything else alive in the image only ever adds to a sample.
;;; MIN of a few runs keeps the least-polluted one, and taking the DIFFERENCE
;;; between two loop lengths cancels whatever the harness itself costs.
;;;
;;; The counts are deliberately small. These assertions compare per-operation
;;; bounds of tens to hundreds of bytes, which the counter resolves at 10^4
;;; iterations as well as at 10^5 (per-op measured stable to 1% across
;;; 400000/100000, 40000/10000 and 20000/5000). Every permanent test costs CI
;;; time in three modes, so the larger counts bought nothing.
;;;
;;; FN takes an iteration count and runs its body that many times. Callers write
;;; the bound in bytes per operation, which is the number the design records
;;; quote, rather than as a product with the loop length.
(defun bytes-per-op (fn &optional (big 40000) (small 10000))
  (flet ((sample (n)
           (let ((best nil))
             (dotimes (r 3 best)
               (let ((before (nth 4 (dotcl:gc-stats))))
                 (funcall fn n)
                 (let ((used (- (nth 4 (dotcl:gc-stats)) before)))
                   (when (or (null best) (< used best)) (setq best used))))))))
    (funcall fn 1000)                   ; warm: first-call JIT is not the subject
    (/ (- (sample big) (sample small)) (float (- big small)))))

;;; --- The core a child dotcl process starts from ---
;;;
;;; Tests about the command line, pack and build start this executable again
;;; and hand it a core. They used compiler/cil-out.sil, which the child then
;;; assembles on every start (about 1.9 s each on an M1, and some files start
;;; dozens of children); compiler/dotcl.core, the FASL form of the same core,
;;; starts in about 0.2 s and is also what a released dotcl ships. The parent
;;; still starts from --asm cil-out.sil, so loading a .sil core stays covered.
;;;
;;; No fallback to the .sil: a missing core stops the suite here, by name,
;;; instead of silently timing a different start path. `make test-regression'
;;; builds it (make compile-core-fasl by hand).
(defun regression-child-core ()
  (or (ignore-errors (namestring (truename "compiler/dotcl.core")))
      (error "compiler/dotcl.core is missing; the child-process tests start from it (make compile-core-fasl)")))

;;; --- Files the push run leaves out ---
;;;
;;; CI runs the suite in two tiers. The run on every push (DOTCL_REGRESSION_TIER
;;; = "push") leaves out a few files that are slow, start child processes, and
;;; have no record of catching a defect on a push: the
;;; `dotcl pack' / `dotcl build' tests (the full run walks the pack path itself)
;;; and the REPL tests that drive a child REPL through a pipe. The full run,
;;; twice a day, loads them ("full"). Unset means full, so a run by hand loads
;;; every file. Any other value is refused rather than guessed at.
;;;
;;; LOAD-FULL-TIER-ONLY loads PATH in the full tier. With :SKIP-UNDER-INTERP T
;;; it behaves as LOAD-SKIP-UNDER-INTERP there instead of LOAD. In the push tier
;;; it loads nothing and counts the file, and REGRESSION-TIER-SUMMARY prints the
;;; count at the end of the run, so the push run says what it did not run.

(defvar *full-tier-loaded-files* 0)
(defvar *full-tier-skipped-files* 0)
(defvar *full-tier-skipped-source-tests* 0)

(defun regression-tier ()
  (let ((tier (dotcl:getenv "DOTCL_REGRESSION_TIER")))
    (cond ((or (null tier) (string= tier "") (string-equal tier "full")) :full)
          ((string-equal tier "push") :push)
          (t (error "DOTCL_REGRESSION_TIER is ~s; expected \"push\", \"full\" or unset" tier)))))

(defun load-full-tier-only (path &key skip-under-interp)
  (if (eq (regression-tier) :push)
      (progn
        (incf *full-tier-skipped-files*)
        (incf *full-tier-skipped-source-tests* (%count-source-deftests path)))
      (progn
        (unless (and skip-under-interp (interpret-mode-p))
          (incf *full-tier-loaded-files*))
        (if skip-under-interp
            ;; Not the files DOTCL_INTERP_UNSKIP brings back: those were measured one by one, and these
            ;; (pack and child-process files) were not.
            (load-skip-under-interp path :unskip nil)
            (load path))))
  t)

(defun regression-tier-summary ()
  (print (list 'REGRESSION-TIER (regression-tier)
               'FULL-TIER-FILES-LOADED *full-tier-loaded-files*
               'FULL-TIER-FILES-SKIPPED *full-tier-skipped-files*
               'DEFTESTS-IN-SOURCE *full-tier-skipped-source-tests*))
  t)

(defmacro with-fasl-load-in-memory ((setting) &body body)
  "Run BODY with DOTCL_FASL_LOAD_IN_MEMORY set to SETTING: \"1\", LOAD builds the
fasl COMPILE-FILE just wrote in memory; \"0\", LOAD reads it from the file."
  `(let ((old (dotnet:static "System.Environment" "GetEnvironmentVariable"
                             "DOTCL_FASL_LOAD_IN_MEMORY")))
     (dotnet:static "System.Environment" "SetEnvironmentVariable"
                    "DOTCL_FASL_LOAD_IN_MEMORY" ,setting)
     (unwind-protect (progn ,@body)
       (dotnet:static "System.Environment" "SetEnvironmentVariable"
                      "DOTCL_FASL_LOAD_IN_MEMORY" old))))
