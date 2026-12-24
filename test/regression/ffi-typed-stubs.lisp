;;; regression: skip-under-interp
;;; DOTNET:%FFI-CALL-PTR with integer / pointer arguments (at most 6) and an integer, pointer or void
;;; result goes through a typed stub: no argument array, no boxing. Every call here gives the same answer
;;; with the typed path on and off (DOTNET:%FFI-TYPED-STUBS), and the typed path stays within a small
;;; number of allocated bytes per call. No timing is measured. The functions are libc's.

#-windows
(progn

(defun fts-fn (name) (dotnet:find-symbol-any name))

(defun fts-both (thunk)
  "(on off): the result of THUNK with the typed stubs on, and with them off."
  (let ((on (progn (dotnet:%ffi-typed-stubs t) (funcall thunk)))
        (off (progn (dotnet:%ffi-typed-stubs nil) (funcall thunk))))
    (dotnet:%ffi-typed-stubs t)
    (list on off)))

(defun fts-same (thunk)
  ;; the first calls of a signature take the general path and build the stub: call twice
  (funcall thunk)
  (let ((r (fts-both thunk))) (if (equal (first r) (second r)) (first r) r)))

(defun fts-error-same (thunk)
  "Like FTS-SAME, for a call that signals: a type error stands for the answer, on the typed path and off it."
  (fts-same (lambda () (handler-case (funcall thunk) (type-error () :type-error)))))

(defun fts-c-string (s)
  (let* ((n (length s)) (p (dotnet:alloc-mem (1+ n))))
    (dotimes (i n) (dotnet:mem-write (char-code (char s i)) :uint8 p i))
    (dotnet:mem-write 0 :uint8 p n)
    p))

(deftest-emitting-only ffi-typed-stubs.int-and-long-arguments
  (let ((abs (fts-fn "abs")) (labs (fts-fn "labs")))
    (list (fts-same (lambda () (dotnet:%ffi-call-ptr abs '(:int) :int -5)))
          (fts-same (lambda () (dotnet:%ffi-call-ptr abs '(:int) :int 7)))
          (fts-error-same (lambda () (dotnet:%ffi-call-ptr abs '(:int) :int nil)))
          (fts-same (lambda () (dotnet:%ffi-call-ptr abs '(:int) :int -2147483647)))
          (fts-same (lambda () (dotnet:%ffi-call-ptr labs '(:int64) :int64 -4611686018427387904)))
          (fts-same (lambda () (dotnet:%ffi-call-ptr labs '(:int64) :int64 -9223372036854775807)))
          (fts-error-same (lambda () (dotnet:%ffi-call-ptr labs '(:int64) :int64 nil)))))
  (5 7 :type-error 2147483647 4611686018427387904 9223372036854775807 :type-error))

(deftest-emitting-only ffi-typed-stubs.unsigned-results-around-2^63
  (let ((strtoull (fts-fn "strtoull"))
        (big (fts-c-string "18446744073709551615"))
        (mid (fts-c-string "9223372036854775808"))
        (small (fts-c-string "42")))
    (prog1 (list (fts-same (lambda () (dotnet:%ffi-call-ptr strtoull '(:pointer :pointer :int) :uint64 big nil 10)))
                 (fts-same (lambda () (dotnet:%ffi-call-ptr strtoull '(:pointer :pointer :int) :uint64 mid nil 10)))
                 (fts-same (lambda () (dotnet:%ffi-call-ptr strtoull '(:pointer :pointer :int) :uint64 small nil 10))))
      (dolist (p (list big mid small)) (dotnet:free-mem p))))
  (18446744073709551615 9223372036854775808 42))

(deftest-emitting-only ffi-typed-stubs.pointers-null-and-void
  (let ((malloc (fts-fn "malloc")) (free (fts-fn "free")) (memcmp (fts-fn "memcmp")))
    (let ((p (dotnet:%ffi-call-ptr malloc '(:uint64) :pointer 16)))
      (list (not (eql p 0))
            (fts-same (lambda () (dotnet:%ffi-call-ptr memcmp '(:pointer :pointer :uint64) :int p p 16)))
            ;; NULL (NIL and 0) where a pointer goes, a void result: the same with the path on and off
            (fts-same (lambda () (dotnet:%ffi-call-ptr free '(:pointer) nil nil)))
            (fts-same (lambda () (dotnet:%ffi-call-ptr free '(:pointer) nil 0)))
            (progn (dotnet:%ffi-call-ptr free '(:pointer) nil p) :freed))))
  (t 0 nil nil :freed))

(deftest-emitting-only ffi-typed-stubs.errno-is-kept
  (let ((open (fts-fn "open")) (path (fts-c-string "/nonexistent-dir-zz/none")))
    (prog1 (list (fts-same (lambda () (dotnet:%ffi-call-ptr open '(:pointer :int) :int path 0)))
                 (progn (dotnet:%ffi-typed-stubs t) (dotnet:%ffi-call-ptr open '(:pointer :int) :int path 0) (dotcl:last-errno))
                 (progn (dotnet:%ffi-typed-stubs nil) (dotnet:%ffi-call-ptr open '(:pointer :int) :int path 0) (dotcl:last-errno)))
      (dotnet:%ffi-typed-stubs t)
      (dotnet:free-mem path)))
  (-1 2 2))

(deftest-emitting-only ffi-typed-stubs.six-arguments
  ;; mmap(addr, length, prot, flags, fd, offset): six integer / pointer arguments
  (let* ((mmap (fts-fn "mmap")) (munmap (fts-fn "munmap"))
         (flags #+darwin #x1002 #-darwin #x22))   ; MAP_PRIVATE | MAP_ANON
    (flet ((map1 () (dotnet:%ffi-call-ptr mmap '(:pointer :uint64 :int :int :int :int64) :pointer nil 4096 3 flags -1 0)))
      (list (let ((p (map1))) (prog1 (and (integerp p) (> p 0) :mapped) (dotnet:%ffi-call-ptr munmap '(:pointer :uint64) :int p 4096)))
            (let ((p (progn (dotnet:%ffi-typed-stubs nil) (map1)))) (dotnet:%ffi-typed-stubs t)
              (prog1 (and (integerp p) (> p 0) :mapped) (dotnet:%ffi-call-ptr munmap '(:pointer :uint64) :int p 4096))))))
  (:mapped :mapped))

(deftest-emitting-only ffi-typed-stubs.arguments-the-fast-path-leaves-alone
  ;; a string where a pointer goes, a float, a short integer: the general path converts them as before;
  ;; T where an integer goes is a type error, not 1
  (let ((strlen (fts-fn "strlen")) (sqrt (fts-fn "sqrt")) (abs (fts-fn "abs")))
    (list (fts-same (lambda () (dotnet:%ffi-call-ptr strlen '(:pointer) :uint64 "hello")))
          (fts-same (lambda () (dotnet:%ffi-call-ptr sqrt '(:double) :double 16d0)))
          (fts-error-same (lambda () (dotnet:%ffi-call-ptr abs '(:int) :int t)))
          (handler-case (dotnet:%ffi-call-ptr abs '(:int) :int "x") (error () :error))))
  (5 4.0d0 :type-error :error))

(deftest-emitting-only ffi-typed-stubs.allocation-stays-small
  ;; the typed path allocates the argument array of the call and little else
  (let ((abs (fts-fn "abs")))
    (dotnet:%ffi-typed-stubs t)
    (dotimes (i 20000) (dotnet:%ffi-call-ptr abs '(:int) :int -5))
    (< (/ (min-allocated-bytes-logged (lambda () (dotimes (i 10000) (dotnet:%ffi-call-ptr abs '(:int) :int -5))
      )) 10000.0) 120))
  t)

) ; #-windows
