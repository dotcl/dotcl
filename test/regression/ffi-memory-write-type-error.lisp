;;; regression: skip-under-interp
;;; A memory write of an integer outside the type of the access signals a TYPE-ERROR (as a safe
;;; store does in SBCL: SIMPLE-TYPE-ERROR), with the datum and the integer type. hyperluminal-mem
;;; finds the width of a CPU word by writing 1, 3, 7, ... until the write signals, catching
;;; TYPE-ERROR and SIMPLE-ERROR; a bare ERROR escaped its HANDLER-CASE and stopped the load.

(defun %mwte-write (value type)
  (let ((p (dotnet:alloc-mem 8)))
    (unwind-protect
         (handler-case (progn (dotnet:mem-write value type p 0) :wrote)
           (type-error (c) (list :type-error (type-error-datum c) (type-error-expected-type c))))
      (dotnet:free-mem p))))

(deftest ffi-memory-write-type-error.uint64-too-large
  (%mwte-write 36893488147419103231 :uint64)
  (:type-error 36893488147419103231 (unsigned-byte 64)))

(deftest ffi-memory-write-type-error.uint64-negative
  (%mwte-write -1 :uint64)
  (:type-error -1 (unsigned-byte 64)))

(deftest ffi-memory-write-type-error.int64-too-large
  (%mwte-write 9223372036854775808 :int64)
  (:type-error 9223372036854775808 (signed-byte 64)))

(deftest ffi-memory-write-type-error.non-integer
  (%mwte-write "x" :uint64)
  (:type-error "x" integer))

(deftest ffi-memory-write-type-error.in-range-still-written
  (list (%mwte-write 18446744073709551615 :uint64) (%mwte-write -9223372036854775808 :int64))
  (:wrote :wrote))

;;; The width probe of hyperluminal-mem, as written there.
(deftest ffi-memory-write-type-error.word-width-probe
  (let ((p (dotnet:alloc-mem 8)) (bits-per-word 1))
    (unwind-protect
         (block probe
           (loop for i = 1 then (logior (ash i 1) 1)
                 for bits = 1 then (1+ bits)
                 do (handler-case
                        (progn (dotnet:mem-write i :uint64 p 0)
                               (unless (eql i (dotnet:mem-read :uint64 p 0)) (error "readback"))
                               (setf bits-per-word bits))
                      (simple-error () (return-from probe bits-per-word))
                      (type-error () (return-from probe bits-per-word)))))
      (dotnet:free-mem p)))
  64)

;;; 8 / 16 / 32-bit slots: the signed and the unsigned range of the width both pass (-1 and 255 for a byte, as
;;; for a native call argument); a value outside both is a TYPE-ERROR, not its low bits.
(defun %mwte-roundtrip (value type read-type)
  (let ((p (dotnet:alloc-mem 8)))
    (unwind-protect
         (handler-case (progn (dotnet:mem-write value type p 0) (dotnet:mem-read read-type p 0))
           (type-error () :type-error))
      (dotnet:free-mem p))))

(deftest ffi-memory-write-type-error.narrow-out-of-range
  (list (%mwte-roundtrip 300 :int8 :uint8) (%mwte-roundtrip 256 :uint8 :uint8) (%mwte-roundtrip -129 :int8 :int8)
        (%mwte-roundtrip 65536 :uint16 :uint16) (%mwte-roundtrip -32769 :int16 :int16)
        (%mwte-roundtrip (expt 2 40) :int :int) (%mwte-roundtrip 4294967296 :uint32 :uint32)
        (%mwte-roundtrip -2147483649 :int32 :int32) (%mwte-roundtrip (expt 2 70) :int :int)
        (%mwte-roundtrip 1.5 :int8 :int8) (%mwte-roundtrip "x" :int :int))
  (:type-error :type-error :type-error :type-error :type-error :type-error :type-error :type-error
   :type-error :type-error :type-error))

(deftest ffi-memory-write-type-error.narrow-boundaries-pass
  (list (%mwte-roundtrip -128 :int8 :int8) (%mwte-roundtrip 127 :int8 :int8) (%mwte-roundtrip 255 :int8 :uint8)
        (%mwte-roundtrip 0 :uint8 :uint8) (%mwte-roundtrip 255 :uint8 :uint8) (%mwte-roundtrip -1 :uint8 :int8)
        (%mwte-roundtrip -32768 :int16 :int16) (%mwte-roundtrip 65535 :uint16 :uint16)
        (%mwte-roundtrip -2147483648 :int :int) (%mwte-roundtrip 4294967295 :uint32 :uint32)
        (%mwte-roundtrip 4294967295 :int32 :uint32))
  (-128 127 255 0 255 -1 -32768 65535 -2147483648 4294967295 4294967295))

(deftest ffi-memory-write-type-error.wide-and-float-boundaries-pass
  (list (%mwte-roundtrip (1- (expt 2 63)) :int64 :int64) (%mwte-roundtrip (- (expt 2 63)) :int64 :int64)
        (%mwte-roundtrip 0 :uint64 :uint64) (%mwte-roundtrip (1- (expt 2 64)) :uint64 :uint64)
        (%mwte-roundtrip (expt 2 63) :int64 :int64) (%mwte-roundtrip 2.5d0 :double :double)
        (%mwte-roundtrip 2.5f0 :float :float) (%mwte-roundtrip 3 :double :double))
  (9223372036854775807 -9223372036854775808 0 18446744073709551615 :type-error 2.5d0 2.5f0 3.0d0))

(defun %mwte-via-variable (value type)
  (%mwte-roundtrip value type type))

(deftest ffi-memory-write-type-error.narrow-through-variable-type
  (list (%mwte-via-variable 300 :int8) (%mwte-via-variable 127 :int8) (%mwte-via-variable 70000 :uint16))
  (:type-error 127 :type-error))
