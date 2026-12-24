;;; FILL of a vector backed by an unboxed numeric array stores the first element through the checked
;;; store and fills the rest as one block; anything that is not an element of the array, a displaced
;;; vector and a list keep their old answers.

(defun fnb-hits () (dotnet:static "DotCL.Runtime" "SeqFillBlockHits"))

(defun fnb-fill (type n item &rest keys)
  (let* ((v (make-array n :element-type type :initial-element (if (subtypep type 'float) (coerce 0 type) 0)))
         (h0 (fnb-hits)))
    (apply #'fill v item keys)
    (list (coerce v 'list) (- (fnb-hits) h0))))

(deftest fill-numeric.u8
  (list (fnb-fill '(unsigned-byte 8) 5 7)
        (fnb-fill '(unsigned-byte 8) 5 255 :start 1 :end 4)
        (fnb-fill '(unsigned-byte 8) 0 9)
        (fnb-fill '(unsigned-byte 8) 1 9)
        (fnb-fill '(unsigned-byte 8) 5 9 :start 2 :end 2))
  (((7 7 7 7 7) 1) ((0 255 255 255 0) 1) (nil 1) ((9) 1) ((0 0 0 0 0) 1)))

(deftest fill-numeric.widths-and-limits
  (list (fnb-fill '(unsigned-byte 16) 3 65535)
        (fnb-fill '(unsigned-byte 32) 3 4294967295)
        (fnb-fill '(unsigned-byte 64) 3 18446744073709551615)
        (fnb-fill '(signed-byte 8) 3 -128)
        (fnb-fill '(signed-byte 32) 3 -2147483648)
        (fnb-fill '(signed-byte 64) 3 -9223372036854775808)
        (fnb-fill 'double-float 3 1.5d0)
        (fnb-fill 'single-float 3 2.5f0)
        (fnb-fill 'fixnum 3 most-positive-fixnum))
  (((65535 65535 65535) 1) ((4294967295 4294967295 4294967295) 1)
   ((18446744073709551615 18446744073709551615 18446744073709551615) 1)
   ((-128 -128 -128) 1) ((-2147483648 -2147483648 -2147483648) 1)
   ((-9223372036854775808 -9223372036854775808 -9223372036854775808) 1)
   ((1.5d0 1.5d0 1.5d0) 1) ((2.5f0 2.5f0 2.5f0) 1)
   ((#.most-positive-fixnum #.most-positive-fixnum #.most-positive-fixnum) 1)))

(deftest fill-numeric.not-an-element
  (flet ((try (type item)
           (let ((v (make-array 3 :element-type type :initial-element (if (subtypep type 'float) (coerce 0 type) 0))))
             (list (handler-case (progn (fill v item) :ok) (error () :error))
                   (coerce v 'list)))))
    (list (try '(unsigned-byte 8) 256)
          (try '(unsigned-byte 8) -1)
          (try '(unsigned-byte 8) 1.5)
          (try '(unsigned-byte 8) nil)
          (try '(unsigned-byte 32) 4294967296)
          (try '(unsigned-byte 64) -1)
          (try '(unsigned-byte 64) 18446744073709551616)
          (try '(signed-byte 8) 128)
          (try 'double-float 1)
          (try 'single-float 1.5d0)))
  ((:error (0 0 0)) (:error (0 0 0)) (:error (0 0 0)) (:error (0 0 0)) (:error (0 0 0))
   (:error (0 0 0)) (:error (0 0 0)) (:error (0 0 0)) (:error (0.0d0 0.0d0 0.0d0))
   (:error (0.0f0 0.0f0 0.0f0))))

(deftest fill-numeric.bad-bounds
  (let ((v (make-array 4 :element-type '(unsigned-byte 8) :initial-element 0)))
    (list (handler-case (fill v 1 :start 3 :end 9) (error () :error))
          (handler-case (fill v 1 :start 3 :end 2) (error () :error))
          (coerce v 'list)))
  (:error :error (0 0 0 0)))

(deftest fill-numeric.fill-pointer-and-adjustable
  (let ((v (make-array 6 :element-type '(unsigned-byte 8) :initial-element 0 :fill-pointer 4 :adjustable t))
        (h0 (fnb-hits)))
    (fill v 5)
    (list (coerce v 'list) (- (fnb-hits) h0)
          (progn (setf (fill-pointer v) 6) (coerce v 'list))))
  ((5 5 5 5) 1 (5 5 5 5 0 0)))

(deftest fill-numeric.displaced-and-list-untouched
  (let* ((base (make-array 6 :element-type '(unsigned-byte 8) :initial-element 0))
         (d (make-array 3 :element-type '(unsigned-byte 8) :displaced-to base :displaced-index-offset 2))
         (h0 (fnb-hits)))
    (fill d 9)
    (list (coerce base 'list) (- (fnb-hits) h0)
          (fill (list 1 2 3) 0 :start 1)))
  ((0 0 9 9 9 0) 0 (1 0 0)))
