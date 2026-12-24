;;; DOTNET:MEM-READ / DOTNET:MEM-WRITE with a constant keyword type are compiled to a direct call of a
;;; Runtime method: same answers as the generic function, and no argument array per access.

(defun %md-roundtrip (type value)
  (let ((p (dotnet:alloc-mem 16)))
    (unwind-protect
         (progn (dotnet:mem-write value type p 8)
                (dotnet:mem-read type p 8))
      (dotnet:free-mem p))))

(deftest ffi-mem-direct.values-per-type
  (let ((p (dotnet:alloc-mem 32)))
    (unwind-protect
         (progn
           (dotnet:mem-write -2 :char p 0)
           (dotnet:mem-write 200 :uint8 p 1)
           (dotnet:mem-write -3 :int16 p 2)
           (dotnet:mem-write 65000 :unsigned-short p 4)
           (dotnet:mem-write -70000 :int p 8)
           (dotnet:mem-write 4000000000 :unsigned-int p 12)
           (dotnet:mem-write -5 :int64 p 16)
           (dotnet:mem-write (1- (expt 2 64)) :unsigned-long-long p 24)
           (list (dotnet:mem-read :char p 0) (dotnet:mem-read :uint8 p 1)
                 (dotnet:mem-read :int16 p 2) (dotnet:mem-read :unsigned-short p 4)
                 (dotnet:mem-read :int p 8) (dotnet:mem-read :unsigned-int p 12)
                 (dotnet:mem-read :int64 p 16) (dotnet:mem-read :unsigned-long-long p 24)
                 (%md-roundtrip :long -9) (%md-roundtrip :unsigned-long 77)
                 (%md-roundtrip :double 2.5d0) (%md-roundtrip :float 1.5f0)
                 (%md-roundtrip :pointer 4096)))
      (dotnet:free-mem p)))
  (-2 200 -3 65000 -70000 4000000000 -5 18446744073709551615 -9 77 2.5d0 1.5f0 4096))

(deftest ffi-mem-direct.same-as-generic-function
  (let ((p (dotnet:alloc-mem 16)) (rd #'dotnet:mem-read) (wr #'dotnet:mem-write))
    (unwind-protect
         (progn (funcall wr 0 :int p 0)
                (funcall wr 123 :int p 4)
                (list (dotnet:mem-read :int p 4) (funcall rd :int p 4)
                      (dotnet:mem-read :int p) (funcall rd :int p 0)))
      (dotnet:free-mem p)))
  (123 123 0 0))

(deftest ffi-mem-direct.wrong-value-is-still-an-error
  (let ((p (dotnet:alloc-mem 16)))
    (unwind-protect
         (list (handler-case (progn (dotnet:mem-write "x" :int p 0) :no-error) (error () :error))
               (handler-case (progn (dotnet:mem-write 1 :int "x" 0) :no-error) (error () :error)))
      (dotnet:free-mem p)))
  (:error :error))

(defun %md-loop (p)
  (let ((s 0))
    (dotimes (i 1000)
      (dotnet:mem-write (logand i 127) :uint8 p 3)
      (incf s (dotnet:mem-read :uint8 p 3)))
    s))

(deftest-compiled-only ffi-mem-direct.no-argument-array
  (let ((p (dotnet:alloc-mem 16)))
    (unwind-protect
         (progn (%md-loop p)
                ;; about 100 bytes an access with the argument array and the type name lookup, 0 now
                (< (min-allocated-bytes (lambda () (%md-loop p))) 20000))
      (dotnet:free-mem p)))
  t)
