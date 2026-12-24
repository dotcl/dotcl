;;; Entering a HANDLER-CASE or a RESTART-CASE without anything being signaled allocates little: the
;;; binding of a handler-case clause is made once per site, and a restart is its own tag. What a signal does
;;; with them (clause selection, restarts, nesting, non-local exits) must not change.

(define-condition cea-a (error) ())
(define-condition cea-b (cea-a) ())
(defun cea-id (x) x)

(defun cea-hc-1 (x) (handler-case (cea-id x) (error () :err)))
(defun cea-hc-3 (x) (handler-case (cea-id x) (cea-b () :b) (cea-a () :a) (warning () :w)))
(defun cea-rc-1 (x) (restart-case (cea-id x) (abort () :ab)))
(defun cea-rc-3 (x) (restart-case (cea-id x) (abort () :ab) (use-new (n) :report "use new" n) (continue () :c)))
(defun cea-ie (x) (ignore-errors (cea-id x)))
(defun cea-sr (x) (with-simple-restart (abort "abort it") (cea-id x)))

(deftest-compiled-only condition-entry-alloc.no-signal-budgets
  (let ((rows nil))
    ;; Before the change: handler-case 80 B, restart-case (3 clauses) 432 B, (1 clause) 176 B.
    (dolist (spec (list (list "handler-case 1" 48 (lambda () (cea-hc-1 1)))
                        (list "handler-case 3" 48 (lambda () (cea-hc-3 1)))
                        (list "ignore-errors" 48 (lambda () (cea-ie 1)))
                        (list "restart-case 1" 112 (lambda () (cea-rc-1 1)))
                        (list "restart-case 3" 280 (lambda () (cea-rc-3 1)))
                        (list "with-simple-restart" 112 (lambda () (cea-sr 1)))))
      (funcall (third spec))
      (let ((got (/ (min-allocated-bytes (lambda () (dotimes (i 1000) (funcall (third spec)))) 5) 1000.0)))
        (when (> got (+ (second spec) 8)) (push (list (first spec) got) rows))))
    rows)
  nil)

;;; ---- what a signal does ----

(deftest condition-entry-alloc.handler-case-clauses
  (list (handler-case (error 'cea-b) (cea-b () :b) (cea-a () :a) (warning () :w))
        (handler-case (error 'cea-a) (cea-b () :b) (cea-a () :a) (warning () :w))
        (handler-case (warn "x") (cea-b () :b) (cea-a () :a) (warning () :w))
        (handler-case (error "x") (cea-b () :b) (cea-a () :a) (error () :other))
        (handler-case 5 (error () :err) (:no-error (v) (list :ok v)))
        (loop repeat 3 collect (handler-case (error 'cea-a) (cea-a () :again)))
        (handler-case (error 'cea-b) ((or cea-a warning) () :compound)))
  (:b :a :w :other (:ok 5) (:again :again :again) :compound))

(defun cea-nest (n)
  ;; The same handler-case site, entered recursively: each level catches its own error.
  (handler-case (if (zerop n) (error 'cea-a) (list n (cea-nest (1- n))))
    (cea-a () (list :caught n))))

(deftest condition-entry-alloc.handler-case-same-site-nested
  (cea-nest 3)
  (3 (2 (1 (:caught 0)))))

(deftest condition-entry-alloc.handler-case-inner-declines
  (handler-case (handler-case (error 'cea-a) (warning () :inner-w))
    (cea-a () :outer-a))
  :outer-a)

(deftest condition-entry-alloc.restart-case-invoke
  (list (restart-case (invoke-restart 'abort) (abort () :ab) (continue () :c))
        (restart-case (invoke-restart 'use-new 7) (use-new (n) :report "r" (list :used n)))
        (restart-case (progn (invoke-restart 'continue) :not-reached) (abort () :ab) (continue () :c))
        (restart-case (mapcar #'restart-name (compute-restarts)) (a1 () 1))
        (restart-case (if (find-restart 'a2) :found :missing) (a2 () 1))
        (if (find-restart 'a2) :still-there :gone))
  (:ab (:used 7) :c (a1) :found :gone))

(deftest condition-entry-alloc.restart-case-nonlocal-exit
  (list (block b (restart-case (return-from b :left) (abort () 1)))
        (if (find-restart 'abort-not-defined-here) :leak :clean)
        (catch 'cea-tag (restart-case (throw 'cea-tag :thrown) (continue () 1)))
        (let ((r nil)) (restart-case (setq r (restart-name (find-restart 'rep))) (rep () :report "the report" 3)) r))
  (:left :clean :thrown rep))

(deftest condition-entry-alloc.restart-case-with-condition
  ;; A restart invoked from a handler the signal found, with the condition's restarts associated.
  (handler-bind ((cea-a (lambda (c) (declare (ignore c)) (invoke-restart 'use-new 42))))
    (restart-case (progn (error 'cea-a) :not-reached)
      (use-new (n) (list :got n))))
  (:got 42))

(deftest condition-entry-alloc.with-simple-restart
  (list (with-simple-restart (abort "abort it") (invoke-restart 'abort))
        (multiple-value-list (with-simple-restart (abort "abort it") (invoke-restart 'abort)))
        (with-simple-restart (abort "abort it") :fine))
  (nil (nil t) :fine))
