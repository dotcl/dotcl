;;; A raw .NET InvalidOperationException that says a collection was changed by two threads at once
;;; ("exclusive access" / "concurrent update", what Dictionary and HashSet throw) becomes a
;;; PROGRAM-ERROR whose text also holds the first frames of the .NET stack, so the one failure in a
;;; long run names the table. Any other exception keeps its bare message. The exceptions here are
;;; thrown on purpose: DOTNET:AWAIT rethrows the exception of a faulted task.

(defun %ccus-throw (message)
  (dotnet:await (dotnet:static "System.Threading.Tasks.Task" "FromException"
                               (dotnet:new "System.InvalidOperationException" message))))

(defun %ccus-text (message)
  (handler-case (progn (%ccus-throw message) nil)
    (error (c) (princ-to-string c))))

(defun %ccus-count (needle text)
  (loop with start = 0
        for pos = (search needle text :start2 start)
        while pos count t do (setq start (+ pos (length needle)))))

(deftest clr-concurrent-update-stack.exclusive-access
  (let ((text (%ccus-text "Operations that change non-concurrent collections must have exclusive access.")))
    (list (eql 0 (search "Operations that change" text))
          (and (search "[.NET InvalidOperationException, first " text) t)
          (<= 1 (%ccus-count "   at " text) 12)))
  (t t t))

(deftest clr-concurrent-update-stack.concurrent-update
  (let ((text (%ccus-text "A concurrent update was performed on this collection and corrupted its state.")))
    (list (and (search "[.NET InvalidOperationException" text) t)
          (<= 1 (%ccus-count "   at " text) 12)))
  (t t))

(deftest clr-concurrent-update-stack.other-message-unchanged
  (let ((text (%ccus-text "Collection was modified; enumeration operation may not execute.")))
    (list text (%ccus-count "   at " text)))
  ("Collection was modified; enumeration operation may not execute." 0))

(deftest clr-concurrent-update-stack.plain-message-unchanged
  (%ccus-text "cus boom")
  "cus boom")

(deftest clr-concurrent-update-stack.still-a-program-error
  (handler-case (%ccus-throw "must have exclusive access") (program-error () :program-error))
  :program-error)
