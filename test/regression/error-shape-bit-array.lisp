;;; The TYPE-ERROR of a bit operation on arrays of different dimensions names the offending
;;; array as its datum and the type the first argument demands (an array of bits with its
;;; dimensions) as its expected type.

(defun %esba-error (thunk)
  (handler-case (progn (funcall thunk) :no-error)
    (type-error (e) (list (type-error-datum e) (type-error-expected-type e)))))

(deftest error-shape-bit-array.dimension-mismatch
  (list (%esba-error (lambda () (bit-and #*101 #*11)))
        (%esba-error (lambda () (bit-ior #*101 #*101 #*11)))
        (%esba-error (lambda () (bit-not #*101 #*11)))
        (let ((a (make-array '(2 2) :element-type 'bit :initial-element 1)))
          (%esba-error (lambda () (bit-xor a #*1111)))))
  ((#*11 (array bit (3))) (#*11 (array bit (3))) (#*11 (array bit (3)))
   (#*1111 (array bit (2 2)))))

(deftest error-shape-bit-array.valid-inputs
  (let ((a (make-array '(2 2) :element-type 'bit :initial-element 1))
        (b (make-array '(2 2) :element-type 'bit :initial-element 0))
        (r (make-array 3 :element-type 'bit)))
    (list (bit-and #*101 #*110)
          (bit-ior #*101 #*110 r)
          r
          (equal (array-dimensions (bit-and a b)) '(2 2))
          (aref (bit-ior a b) 1 1)
          (bit-not #*101)
          (let ((x (copy-seq #*101))) (bit-xor x #*111 t) x)))
  (#*100 #*111 #*111 t 1 #*010 #*010))
