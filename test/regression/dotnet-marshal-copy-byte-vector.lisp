;;; Marshal.Copy between a Lisp (unsigned-byte 8) vector and native memory takes the byte[] overloads: the first
;;; overload the binder found for the vector was the int[] one (the vector converted to a copy, three ints written
;;; for three bytes: 12 bytes into a block sized for 3), and a copy back into the vector wrote into a discarded
;;; copy. The native block below is canary-filled around the copied bytes; the values are exact.

(defconstant +dmc-m+ "System.Runtime.InteropServices.Marshal")

(defun %dmc-bytes (p n)
  (loop for i below n collect (dotnet:static +dmc-m+ "ReadByte" p i)))

(deftest-compiled-only dotnet-marshal-copy-byte-vector.to-native-writes-only-the-bytes
  (let ((p (dotnet:static +dmc-m+ "AllocHGlobal" 16))
        (src (make-array 3 :element-type '(unsigned-byte 8) :initial-contents '(1 2 3))))
    (unwind-protect
         (progn
           (dotimes (i 16) (dotnet:static +dmc-m+ "WriteByte" p i 170))
           (dotnet:static +dmc-m+ "Copy" src 0 p 3)
           (%dmc-bytes p 16))
      (dotnet:static +dmc-m+ "FreeHGlobal" p)))
  (1 2 3 170 170 170 170 170 170 170 170 170 170 170 170 170))

(deftest-compiled-only dotnet-marshal-copy-byte-vector.from-native-fills-the-vector
  (let ((p (dotnet:static +dmc-m+ "AllocHGlobal" 8))
        (dst (make-array 3 :element-type '(unsigned-byte 8) :initial-element 0)))
    (unwind-protect
         (progn
           (dotnet:static +dmc-m+ "WriteByte" p 0 9)
           (dotnet:static +dmc-m+ "WriteByte" p 1 8)
           (dotnet:static +dmc-m+ "WriteByte" p 2 7)
           (dotnet:static +dmc-m+ "Copy" p dst 0 3)
           (coerce dst 'list))
      (dotnet:static +dmc-m+ "FreeHGlobal" p)))
  (9 8 7))

(deftest-compiled-only dotnet-marshal-copy-byte-vector.dotnet-arrays-and-other-widths-still-work
  (let ((p (dotnet:static +dmc-m+ "AllocHGlobal" 16))
        (ints (make-array 2 :element-type '(signed-byte 32) :initial-contents '(100000 -2)))
        (bytes (dotnet:new-array "System.Byte" 5 6 7)))
    (unwind-protect
         (progn
           (dotnet:static +dmc-m+ "Copy" ints 0 p 2)
           (list (dotnet:static +dmc-m+ "ReadInt32" p 0) (dotnet:static +dmc-m+ "ReadInt32" p 4)
                 (progn (dotnet:static +dmc-m+ "Copy" bytes 0 p 3) (%dmc-bytes p 3))))
      (dotnet:static +dmc-m+ "FreeHGlobal" p)))
  (100000 -2 (5 6 7)))
