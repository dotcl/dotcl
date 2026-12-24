;;; LENGTH and ELT of a .NET array or list read it where it is. They used to copy the whole sequence into a
;;; vector of boxed elements first, so one LENGTH of a 55 MB byte[] (File.ReadAllBytes) was 2.9 GB of
;;; allocation and an ELT in a loop over it was quadratic.

(require "dotnet-class")

(defun dael-bytes-allocated () (dotnet:static "System.GC" "GetAllocatedBytesForCurrentThread"))

(defmacro dael-allocation (n form)
  `(min-allocated-bytes-logged (lambda () (dotimes (i ,n) ,form))))

(deftest dotnet-array-length-elt-no-copy.length-of-a-big-array-allocates-no-copy
  (let ((b (dotnet:make-array "System.Byte" 1000000)))
    (length b)
    ;; 20 calls on 1,000,000 elements: a copy is 24+ MB each, the answer itself a few dozen bytes
    (< (dael-allocation 20 (length b)) 100000))
  t)

(deftest dotnet-array-length-elt-no-copy.elt-of-a-big-array-allocates-no-copy
  (let ((b (dotnet:make-array "System.Byte" 1000000)))
    (setf (aref b 999999) 7)
    (elt b 0)
    (list (elt b 999999) (< (dael-allocation 20 (elt b 999999)) 100000)))
  (7 t))

(deftest dotnet-array-length-elt-no-copy.list-and-other-arrays
  (let ((l (dotnet:new "System.Collections.Generic.List`1[System.Int32]")))
    (dotimes (i 1000) (dotnet:invoke l "Add" (* i 2)))
    (length l) (elt l 5)
    (list (length l) (elt l 999) (elt l 0)
          (< (dael-allocation 50 (progn (length l) (elt l 500))) 100000)
          (length (dotnet:make-array "System.Byte" 0))
          (length (dotnet:new-array "System.String" "a" "b"))
          (elt (dotnet:new-array "System.String" "a" "b") 1)
          (elt (dotnet:new-array "System.Double" 1.5d0) 0)
          (elt (dotnet:new-array "System.Int64" 4294967296) 0)))
  (1000 1998 0 t 0 2 "b" 1.5d0 4294967296))

(deftest dotnet-array-length-elt-no-copy.bounds-and-non-sequences
  (let ((b (dotnet:make-array "System.Byte" 4))
        (l (dotnet:new "System.Collections.Generic.List`1[System.Int32]"))
        (d (dotnet:new "System.Collections.Generic.Dictionary`2[System.String,System.Int32]")))
    (dotnet:invoke l "Add" 1)
    (list (handler-case (elt b 4) (error () :out-of-range))
          (handler-case (elt b -1) (error () :negative))
          (handler-case (elt l 1) (error () :out-of-range))
          (handler-case (length d) (error () :dictionary-is-not-a-sequence))
          (length "abc")))
  (:out-of-range :negative :out-of-range :dictionary-is-not-a-sequence 3))
