;;; A string passed to dotnet:%ffi-call where a pointer is declared is copied to native memory for the call. The
;;; copy used to be left allocated (every call leaked its string); it is freed when the call returns. The two
;;; counts are exact: every copy made is freed, and the results are those of the call.

(defvar *fsa-libc*
  #+windows "msvcrt"
  #+darwin "libc"
  #-(or windows darwin) "libc.so.6")

;; msvcrt exports _strdup, not strdup (the Windows failure of gates 1195-1197 was "Unable to find an entry point named strdup").
(defvar *fsa-strdup* #+windows "_strdup" #-windows "strdup")

(defun %fsa-stats () (dotcl::%ffi-string-arg-stats))

(defun %fsa-strlen-loop (n)
  (let ((r 0)) (dotimes (i n) (setq r (dotnet:%ffi-call *fsa-libc* "strlen" '(:string) :unsigned-long "abcdefgh"))) r))

(deftest-compiled-only ffi-string-argument-freed.every-copy-is-freed
  (progn
    (%fsa-strlen-loop 3)
    (let* ((before (%fsa-stats))
           (r (%fsa-strlen-loop 400))
           (after (%fsa-stats)))
      (list r (- (car after) (car before)) (- (cdr after) (cdr before)))))
  (8 400 400))

;;; (ok string allocated freed) of two string arguments and a pointer result, measured the same way everywhere.
(defun %fsa-two-strings ()
  (let ((before (progn (dotnet:%ffi-call *fsa-libc* "abs" (quote (:int)) :int -1) (%fsa-stats))))
    (let ((cmp (dotnet:%ffi-call *fsa-libc* "strcmp" '(:string :string) :int "abc" "abd"))
          (dup (dotnet:%ffi-call *fsa-libc* *fsa-strdup* '(:string) :ptr "copied")))
      (prog1 (let ((after (%fsa-stats)))
               (list (minusp cmp)
                     (dotnet:static "System.Runtime.InteropServices.Marshal" "PtrToStringAnsi" dup)
                     (- (car after) (car before))
                     (- (cdr after) (cdr before))))
        (dotnet:%ffi-call *fsa-libc* "free" '(:ptr) :void dup)))))

(deftest-compiled-only ffi-string-argument-freed.two-strings-and-a-pointer-result
  (%fsa-two-strings)
  (t "copied" 3 3))

(deftest-compiled-only ffi-string-argument-freed.integers-and-nil-copy-nothing
  (let ((before (%fsa-stats)))
    (dotnet:%ffi-call *fsa-libc* "labs" '(:long) :long -9)
    (dotnet:%ffi-call *fsa-libc* "abs" (quote (:int)) :int -3)
    (equal before (%fsa-stats)))
  t)

;;; An argument that does not convert leaves no copy behind: the string the earlier argument was copied to is freed
;;; when the call fails, not by the next call of the thread (whose own copies were then counted with it).
(deftest-compiled-only ffi-string-argument-freed.failed-conversion-frees-at-once
  (let ((before (%fsa-stats)))
    (handler-case (dotnet:%ffi-call *fsa-libc* "strcmp" '(:string :int) :int "abc" 1.5d0)
      (error () nil))
    (let ((after (%fsa-stats)))
      (list (- (car after) (car before)) (- (cdr after) (cdr before)))))
  (1 1))
