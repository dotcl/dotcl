;;; NIL and T are not integers. A native call that is handed one for an
;;; integer parameter (:int :uint :long :ulong) signals a TYPE-ERROR instead of
;;; passing 0 or 1: NIL as a file descriptor was descriptor 0, stdin, and made
;;; libuv abort. What must keep working is next to it: integers at their
;;; extremes, :bool taking T / NIL, a :pointer taking NIL as the null pointer,
;;; and a callback that answers NIL for an int result (0).

(defvar *fian-libc*
  #+windows "msvcrt"
  #+darwin "libc"
  #-(or windows darwin) "libc.so.6")

(defun %fian-call (name types ret &rest args)
  (handler-case (apply #'dotnet:ffi *fian-libc* name :args types :ret ret args)
    (type-error () :type-error)
    (error () :error)))

#+dotcl-emit
(deftest-emitting-only ffi-int-arg-nil.nil-and-t-are-type-errors
  (list (%fian-call "abs" '(:int) :int nil)
        (%fian-call "abs" '(:int) :int t)
        (%fian-call "labs" '(:long) :long nil)
        (%fian-call "labs" '(:long) :long t)
        (%fian-call "abs" '(:uint) :int nil)
        (%fian-call "labs" '(:ulong) :long nil)
        (%fian-call "abs" '(:int) :int 1.5))
  (:type-error :type-error :type-error :type-error :type-error :type-error :error))

#+dotcl-emit
(deftest-emitting-only ffi-int-arg-nil.the-condition-names-the-datum
  (handler-case (dotnet:ffi *fian-libc* "abs" :args '(:int) :ret :int nil)
    (type-error (c) (list (type-of c) (type-error-datum c))))
  (type-error nil))

#+dotcl-emit
(deftest-emitting-only ffi-int-arg-nil.integers-still-pass
  (list (%fian-call "abs" '(:int) :int 0)
        (%fian-call "abs" '(:int) :int -1)
        (%fian-call "abs" '(:int) :int 2147483647)
        (%fian-call "abs" '(:int) :int -2147483647)
        (%fian-call "labs" '(:long) :long 0)
        (%fian-call "labs" '(:long) :long -1)
        ;; C long is 32 bits on Windows (LLP64), 64 elsewhere: the widest value that fits.
        (%fian-call "labs" '(:long) :long #+windows 2147483647 #-windows 4611686018427387903)
        (%fian-call "labs" '(:long) :long #+windows -2147483647 #-windows -4611686018427387903))
  (0 1 2147483647 2147483647 0 1
   #+windows 2147483647 #-windows 4611686018427387903
   #+windows 2147483647 #-windows 4611686018427387903))

#+dotcl-emit
(deftest-emitting-only ffi-int-arg-nil.bool-takes-t-and-nil
  (list (%fian-call "abs" '(:bool) :int t)
        (%fian-call "abs" '(:bool) :int nil))
  (1 0))

#+dotcl-emit
(deftest-emitting-only ffi-int-arg-nil.pointer-takes-nil-as-null
  ;; free(NULL) does nothing.
  (%fian-call "free" '(:pointer) nil nil)
  nil)

#+dotcl-emit
(deftest-emitting-only ffi-int-arg-nil.the-fast-path-refuses-too
  ;; The same call twice: the second goes through the typed stub the first one prepared.
  (let ((r nil))
    (dotimes (i 3)
      (push (%fian-call "abs" '(:int) :int nil) r)
      (push (%fian-call "abs" '(:int) :int -7) r))
    (nreverse r))
  (:type-error 7 :type-error 7 :type-error 7))

#+dotcl-emit
(defun %fian-qsort-with (cmp)
  (let ((malloc (dotnet:find-symbol-any "malloc"))
        (free (dotnet:find-symbol-any "free"))
        (qsort (dotnet:find-symbol-any "qsort")))
    (if (and malloc free qsort (not (member :windows *features*)))
        (let* ((buf (dotnet:%ffi-call-ptr malloc '(:int64) :pointer 16))
               (cb (dotnet:make-ffi-callback cmp '(:pointer :pointer) :int)))
          (dotnet:%ffi-call-ptr qsort '(:pointer :int64 :int64 :pointer) nil buf 4 4 cb)
          (dotnet:%ffi-call-ptr free '(:pointer) nil buf)
          :returned)
        :no-libc)))

#+dotcl-emit
(deftest-emitting-only ffi-int-arg-nil.callback-answering-nil-is-zero
  (let ((r (%fian-qsort-with (lambda (a b) (declare (ignore a b)) nil))))
    (if (eq r :no-libc) :returned r))
  :returned)
