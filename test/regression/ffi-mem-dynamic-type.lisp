;;; DOTNET:MEM-READ / DOTNET:MEM-WRITE whose type is not a constant at the call site (a CFFI backend
;;; passes the type as a parameter): same answers and errors as with a constant keyword, and no
;;; argument array or type-name string work per access.

(defun %mdt-rt (type value)
  (let ((p (dotnet:alloc-mem 16)))
    (unwind-protect
         (progn (dotnet:mem-write value type p 8) (dotnet:mem-read type p 8))
      (dotnet:free-mem p))))

(deftest ffi-mem-dynamic-type.range-ends
  (let ((types '(:char :int8 :unsigned-char :uint8 :short :int16 :unsigned-short :uint16 :int :int32
                 :unsigned-int :uint32 :long :unsigned-long :long-long :int64 :unsigned-long-long :uint64)))
    (list (mapcar (lambda (ty) (%mdt-rt ty 0)) types)
          (list (%mdt-rt :int8 -128) (%mdt-rt :int8 127) (%mdt-rt :uint8 255) (%mdt-rt :int16 -32768)
                (%mdt-rt :uint16 65535) (%mdt-rt :int32 -2147483648) (%mdt-rt :int32 2147483647)
                (%mdt-rt :uint32 4294967295) (%mdt-rt :int64 (- (expt 2 63))) (%mdt-rt :int64 (1- (expt 2 63)))
                (%mdt-rt :uint64 (1- (expt 2 64)))
                ;; C long is 32 bits on Windows and 64 on Linux and macOS: the largest unsigned long of the OS
                (let ((m (1- (expt 2 (* 8 (dotnet:type-size :unsigned-long)))))) (eql (%mdt-rt :unsigned-long m) m))
                (%mdt-rt :long -1) (%mdt-rt :pointer 4096) (%mdt-rt :double -0.5d0) (%mdt-rt :float 2.25f0))))
  ((0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0)
   (-128 127 255 -32768 65535 -2147483648 2147483647 4294967295 -9223372036854775808 9223372036854775807
    18446744073709551615 t -1 4096 -0.5d0 2.25f0)))

(deftest ffi-mem-dynamic-type.other-spellings
  (list (%mdt-rt "int" 5) (%mdt-rt :bool 1) (%mdt-rt :boolean 0) (%mdt-rt :ulong 77) (%mdt-rt :ptr 8192)
        (%mdt-rt :unsigned-long-long 5) (%mdt-rt :uint16 513))
  (5 1 0 77 8192 5 513))

(deftest ffi-mem-dynamic-type.offsets
  (let ((p (dotnet:alloc-mem 32)) (ty :uint8) (ty2 :int32))
    (unwind-protect
         (progn (dotnet:mem-write 7 ty p 0) (dotnet:mem-write 9 ty p 31) (dotnet:mem-write 123456 ty2 p 4)
                (list (dotnet:mem-read ty p) (dotnet:mem-read ty p 0) (dotnet:mem-read ty p nil)
                      (dotnet:mem-read ty p 31) (dotnet:mem-read ty2 p 4)
                      (funcall #'dotnet:mem-read ty p 31) (funcall #'dotnet:mem-write 3 ty p 1)
                      (dotnet:mem-read ty p 1)))
      (dotnet:free-mem p)))
  (7 7 7 9 123456 9 3 3))

(deftest ffi-mem-dynamic-type.errors
  (let ((p (dotnet:alloc-mem 16)) (bad :no-such-type) (ty :int))
    (unwind-protect
         (flet ((err (thunk) (handler-case (progn (funcall thunk) :no-error) (error () :error))))
           (list (err (lambda () (dotnet:mem-read bad p 0)))
                 (err (lambda () (dotnet:mem-write 1 bad p 0)))
                 (err (lambda () (dotnet:mem-write "x" ty p 0)))
                 (err (lambda () (dotnet:mem-read ty "x" 0)))
                 (err (lambda () (dotnet:mem-read ty p "x")))
                 (err (lambda () (dotnet:mem-read ty)))
                 (err (lambda () (funcall #'dotnet:mem-read ty p 0 1)))))
      (dotnet:free-mem p)))
  (:error :error :error :error :error :error :error))

(defun %mdt-loop (p ty)
  (let ((s 0))
    (dotimes (i 1000)
      (dotnet:mem-write (logand i 127) ty p 3)
      (incf s (dotnet:mem-read ty p 3)))
    s))

(deftest-compiled-only ffi-mem-dynamic-type.no-argument-array
  (let ((p (dotnet:alloc-mem 16)))
    (unwind-protect
         (progn (%mdt-loop p :uint8) (%mdt-loop p :int)
                ;; about 100 bytes an access with the argument array and the type-name lookup, 0 now
                (list (%mdt-loop p :uint8)
                      (< (min-allocated-bytes (lambda () (%mdt-loop p :uint8))) 20000)
                      (< (min-allocated-bytes (lambda () (%mdt-loop p :int))) 20000)))
      (dotnet:free-mem p)))
  (62252 t t))

;;; The same answers as the argument-array entry (what APPLY goes through), for the range ends of each
;;; type at the width the running OS gives it (C long and unsigned long are 4 bytes on Windows).
(defun %mdt-ends (type)
  (let* ((bits (* 8 (dotnet:type-size type)))
         (unsigned (member type '(:unsigned-char :uint8 :unsigned-short :uint16 :unsigned-int :uint32
                                  :unsigned-long :ulong :unsigned-long-long :uint64 :pointer :ptr))))
    (if unsigned
        (list 0 1 (1- (expt 2 bits)))
        (list (- (expt 2 (1- bits))) -1 0 1 (1- (expt 2 (1- bits)))))))

(deftest ffi-mem-dynamic-type.same-as-array-entry
  (let ((p (dotnet:alloc-mem 16)) (bad '()))
    (unwind-protect
         (dolist (ty '(:char :int8 :unsigned-char :uint8 :short :int16 :unsigned-short :uint16 :int :int32
                       :unsigned-int :uint32 :long :unsigned-long :long-long :int64 :unsigned-long-long :uint64
                       :pointer))
           (dolist (v (%mdt-ends ty))
             (let ((w-dyn (progn (dotnet:mem-write v ty p 0) (dotnet:mem-read ty p 0)))
                   (w-arr (progn (apply #'dotnet:mem-write (list v ty p 0)) (apply #'dotnet:mem-read (list ty p 0))))
                   (mixed1 (progn (dotnet:mem-write v ty p 0) (apply #'dotnet:mem-read (list ty p 0))))
                   (mixed2 (progn (apply #'dotnet:mem-write (list v ty p 0)) (dotnet:mem-read ty p 0))))
               (unless (and (eql w-dyn w-arr) (eql w-dyn mixed1) (eql w-dyn mixed2))
                 (push (list ty v w-dyn w-arr mixed1 mixed2) bad)))))
      (dotnet:free-mem p))
    (nreverse bad))
  nil)
