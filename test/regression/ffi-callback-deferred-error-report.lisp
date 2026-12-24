;;; An error in a native callback waits for the native call to return, and callbacks that arrive
;;; meanwhile are dropped. For a call that does not return soon (an event loop) that used to be
;;; silent: the first dropped callback now says so once on *ERROR-OUTPUT*, and the error still
;;; reaches the caller when the call returns.

#+dotcl-emit
(defun %fcder-qsort-with (cmp)
  "Sort four ints with qsort whose comparator is CMP; the printed output and the result."
  (let ((malloc (dotnet:find-symbol-any "malloc"))
        (free (dotnet:find-symbol-any "free"))
        (qsort (dotnet:find-symbol-any "qsort")))
    (if (and malloc free qsort (not (member :windows *features*)))
        (let* ((buf (dotnet:%ffi-call-ptr malloc '(:int64) :pointer 16))
               (cb (dotnet:make-ffi-callback cmp '(:pointer :pointer) :int))
               (out (make-string-output-stream))
               (result (let ((*error-output* out))
                         (handler-case (progn (dotnet:%ffi-call-ptr qsort '(:pointer :int64 :int64 :pointer) nil
                                                                     buf 4 4 cb)
                                              :returned)
                           (error (c) (princ-to-string c))))))
          (dotnet:%ffi-call-ptr free '(:pointer) nil buf)
          (list result (get-output-stream-string out)))
        :no-libc)))

#+dotcl-emit
(deftest-emitting-only ffi-callback-deferred-error-report.said-once
  (let ((r (%fcder-qsort-with (lambda (a b) (declare (ignore a b)) (error "boom")))))
    (if (eq r :no-libc)
        (list "boom" 1)
        (list (first r)
              (let ((text (second r)) (n 0) (start 0) (key "callback error deferred: "))
                (loop for p = (search key text :start2 start)
                      while p do (incf n) (setf start (+ p (length key))))
                n))))
  ("boom" 1))

#+dotcl-emit
(deftest-emitting-only ffi-callback-deferred-error-report.silent-when-nothing-dropped
  (let ((r (%fcder-qsort-with (lambda (a b) (declare (ignore a b)) 0))))
    (if (eq r :no-libc) (list :returned "") r))
  (:returned ""))
