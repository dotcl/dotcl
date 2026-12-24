;;; DOTCL:LAST-ERRNO is the errno a foreign call left, read in the call stub right after the call:
;;; the way a library that wraps read(2) / write(2) tells EAGAIN from ECONNRESET. A foreign
;;; call that fails answers -1 and the reason is here; the first call fills the call cache and
;;; the second takes the cached stub, so both are asserted.

(deftest-emitting-only ffi-last-errno.failed-call-reports-ebadf
  (let ((close-fn (dotnet:find-symbol-any "close")))
    (if (and close-fn (not (member :windows *features*)))
        (let* ((types '(:int32))
               (first (dotnet:%ffi-call-ptr close-fn types :int32 -1))
               (e1 (dotcl:last-errno))
               (second (dotnet:%ffi-call-ptr close-fn types :int32 -1))
               (e2 (dotcl:last-errno)))
          (list first e1 second e2))
        (list -1 9 -1 9)))
  (-1 9 -1 9))

;;; The errno is kept per thread: a foreign call that fails on a second thread leaves its errno
;;; for that thread's LAST-ERRNO, a new thread starts at 0, and the main thread's value is not
;;; touched by the other thread's calls.
(require "dotcl-thread")

(defun %fle-close-bad (close-fn)
  (list (dotnet:%ffi-call-ptr close-fn '(:int32) :int32 -1) (dotcl:last-errno)))

(deftest-emitting-only ffi-last-errno.second-thread
  (let ((close-fn (dotnet:find-symbol-any "close")))
    (if (and close-fn (not (member :windows *features*)))
        (let* ((main-first (%fle-close-bad close-fn))
               (fresh (dotcl-thread:thread-join
                       (dotcl-thread:make-thread (lambda () (dotcl:last-errno)))))
               (second (dotcl-thread:thread-join
                        (dotcl-thread:make-thread (lambda () (%fle-close-bad close-fn)))))
               (twice (dotcl-thread:thread-join
                       (dotcl-thread:make-thread
                        (lambda () (%fle-close-bad close-fn) (%fle-close-bad close-fn)))))
               (main-after (dotcl:last-errno)))
          (list main-first fresh second twice main-after))
        (list '(-1 9) 0 '(-1 9) '(-1 9) 9)))
  ((-1 9) 0 (-1 9) (-1 9) 9))
