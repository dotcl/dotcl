;;; A void* result (NativeMemory.Alloc) comes back as an integer address, and an integer is taken
;;; where a void* parameter is declared (NativeMemory.Free, a read / write through the address):
;;; the pointer used to arrive as an opaque object that no overload accepted back.

(deftest dotnet-void-pointer-roundtrip.alloc-write-read-free
  (let* ((p (dotnet:static "System.Runtime.InteropServices.NativeMemory" "Alloc" 16)))
    (unwind-protect
         (progn
           (dotnet:static "System.Runtime.InteropServices.Marshal" "WriteInt64" p 4242)
           (list (integerp p) (plusp p)
                 (dotnet:static "System.Runtime.InteropServices.Marshal" "ReadInt64" p)))
      (dotnet:static "System.Runtime.InteropServices.NativeMemory" "Free" p)))
  (t t 4242))

(deftest dotnet-void-pointer-roundtrip.alloc-zeroed
  (let ((p (dotnet:static "System.Runtime.InteropServices.NativeMemory" "AllocZeroed" 8)))
    (unwind-protect (dotnet:static "System.Runtime.InteropServices.Marshal" "ReadInt64" p)
      (dotnet:static "System.Runtime.InteropServices.NativeMemory" "Free" p)))
  0)

(deftest dotnet-void-pointer-roundtrip.range-error
  (handler-case (progn (dotnet:static "System.Runtime.InteropServices.NativeMemory" "Free" "x") :no-error)
    (error () :error))
  :error)
