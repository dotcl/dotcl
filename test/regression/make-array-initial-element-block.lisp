;;; MAKE-ARRAY :INITIAL-ELEMENT on an unboxed numeric vector stores the first element through the checked store
;;; and fills the rest as one block. What is stored, and what is rejected, is what the element-at-a-time
;;; loop gave.

(defun miz-hits () (dotnet:static "DotCL.Runtime" "InitialElementBlockFills"))

(defun miz-make (type n item &rest keys)
  (let* ((h0 (miz-hits))
         (v (apply #'make-array n :element-type type :initial-element item keys)))
    (list (coerce (make-array (array-total-size v) :displaced-to v) 'list) (- (miz-hits) h0))))

(deftest make-array-init.sizes
  (list (miz-make '(unsigned-byte 8) 0 7)
        (miz-make '(unsigned-byte 8) 1 7)
        (miz-make '(unsigned-byte 8) 2 7)
        (miz-make '(unsigned-byte 8) 5 0)
        (miz-make '(unsigned-byte 8) 5 255))
  ((nil 0) ((7) 0) ((7 7) 1) ((0 0 0 0 0) 0) ((255 255 255 255 255) 1)))

(deftest make-array-init.widths-and-limits
  (list (miz-make '(unsigned-byte 16) 3 65535)
        (miz-make '(unsigned-byte 32) 3 4294967295)
        (miz-make '(unsigned-byte 64) 3 18446744073709551615)
        (miz-make '(signed-byte 8) 3 -128)
        (miz-make '(signed-byte 16) 3 32767)
        (miz-make '(signed-byte 32) 3 -2147483648)
        (miz-make '(signed-byte 64) 3 -9223372036854775808)
        (miz-make '(unsigned-byte 12) 3 4095)
        (miz-make 'fixnum 3 most-positive-fixnum)
        (miz-make 'double-float 3 1.5d0)
        (miz-make 'single-float 3 2.5f0)
        (miz-make 'character 3 #\a))
  (((65535 65535 65535) 1) ((4294967295 4294967295 4294967295) 1)
   ((18446744073709551615 18446744073709551615 18446744073709551615) 1)
   ((-128 -128 -128) 1) ((32767 32767 32767) 1) ((-2147483648 -2147483648 -2147483648) 1)
   ((-9223372036854775808 -9223372036854775808 -9223372036854775808) 1)
   ((4095 4095 4095) 1)
   ((#.most-positive-fixnum #.most-positive-fixnum #.most-positive-fixnum) 1)
   ((1.5d0 1.5d0 1.5d0) 1) ((2.5f0 2.5f0 2.5f0) 1) ((#\a #\a #\a) 0)))

(deftest make-array-init.not-an-element
  (flet ((try (type item)
           (handler-case (progn (make-array 3 :element-type type :initial-element item) :ok)
             (error () :error))))
    (list (try '(unsigned-byte 8) 256) (try '(unsigned-byte 8) -1) (try '(unsigned-byte 8) 1.5)
          (try '(unsigned-byte 32) 4294967296) (try '(unsigned-byte 32) 100000000000000000000)
          (try '(unsigned-byte 64) -1) (try '(unsigned-byte 64) 18446744073709551616)
          (try '(signed-byte 8) 128) (try '(signed-byte 32) 2147483648) (try '(unsigned-byte 12) 4096)
          (try 'double-float 1) (try 'single-float 1.5d0) (try 'character 65)))
  (:error :error :error :error :error :error :error :error :error :error :error :error :error))

(deftest make-array-init.negative-zero-is-kept
  (list (miz-make 'double-float 3 -0.0d0)
        (miz-make 'single-float 3 -0.0f0)
        (miz-make 'double-float 3 0.0d0))
  (((-0.0d0 -0.0d0 -0.0d0) 1) ((-0.0f0 -0.0f0 -0.0f0) 1) ((0.0d0 0.0d0 0.0d0) 0)))

(deftest make-array-init.shapes
  (let ((a (make-array '(2 3) :element-type '(unsigned-byte 32) :initial-element 9))
        (b (make-array 4 :element-type '(signed-byte 16) :initial-element -3 :fill-pointer 2 :adjustable t)))
    (list (list (aref a 0 0) (aref a 1 2) (array-total-size a))
          (list (length b) (aref b 1) (progn (setf (fill-pointer b) 4) (aref b 3)))))
  ((9 9 6) (2 -3 -3)))

(deftest-compiled-only make-array-init.block-fill-is-taken
  (let ((h0 (miz-hits)))
    (make-array 1000 :element-type '(unsigned-byte 8) :initial-element 7)
    (make-array 1000 :element-type '(unsigned-byte 32) :initial-element 7)
    (make-array 1000 :element-type 'double-float :initial-element 7d0)
    (make-array 1000 :element-type '(unsigned-byte 8) :initial-element 0)
    (- (miz-hits) h0))
  3)
