;;; SUBSEQ of a numeric vector copies the piece as a block; the element type, contents and the
;;; bounds errors are those of the element-by-element copy.

(defun %snv-fill (type n)
  (let ((a (make-array n :element-type type)))
    (dotimes (i n a) (setf (aref a i) (coerce (mod (* i 7) 100) (if (eq type 'double-float) 'double-float 'integer))))))

(deftest subseq-numeric-vector.u8
  (let* ((a (%snv-fill '(unsigned-byte 8) 20)) (s (subseq a 3 9)))
    (list (type-of s) (coerce s 'list) (coerce (subseq a 15) 'list) (length (subseq a 4 4))))
  ((SIMPLE-ARRAY (UNSIGNED-BYTE 8) (6)) (21 28 35 42 49 56) (5 12 19 26 33) 0))

(deftest subseq-numeric-vector.double
  (let* ((a (%snv-fill 'double-float 10)) (s (subseq a 2 5)))
    (list (type-of s) (coerce s 'list)))
  ((SIMPLE-ARRAY DOUBLE-FLOAT (3)) (14.0d0 21.0d0 28.0d0)))

(deftest subseq-numeric-vector.fresh-copy
  (let* ((a (%snv-fill '(unsigned-byte 32) 8)) (s (subseq a 2 6)))
    (setf (aref s 0) 999)
    (list (aref a 2) (aref s 0)))
  (14 999))

(deftest subseq-numeric-vector.adjustable-fill-pointer
  (let ((a (make-array 10 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 6
                          :initial-contents '(0 1 2 3 4 5 6 7 8 9))))
    (list (coerce (subseq a 1 4) 'list) (coerce (subseq a 2) 'list)
          (handler-case (subseq a 2 8) (error () :error))))
  ((1 2 3) (2 3 4 5) :error))

(defun %snv-alloc (thunk)
  (funcall thunk)
  (min-allocated-bytes-logged thunk 3))

(deftest subseq-numeric-vector.allocates-the-piece-only
  (let ((a (make-array 100000 :element-type '(unsigned-byte 8) :initial-element 5)))
    (< (%snv-alloc (lambda () (subseq a 10 99990))) 200000))
  t)
