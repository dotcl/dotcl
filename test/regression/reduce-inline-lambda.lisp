;;; (REDUCE #'(LAMBDA (A B) ...) SEQ :INITIAL-VALUE INIT) over a vector is a loop with the lambda applied in place, so the accumulator is a
;;; local the compiler can type (png-read's CRC table lookup: a call and a box per byte before). Lists and other sequences take the
;;; function. Same values, same evaluation order.

(defvar *%ri-table* (let ((a (make-array 256 :element-type '(unsigned-byte 32))))
                      (dotimes (n 256) (let ((c n)) (dotimes (k 8) (setf c (if (logtest c 1) (logxor #xedb88320 (ash c -1)) (ash c -1)))) (setf (aref a n) c)))
                      a))
(declaim (type (simple-array (unsigned-byte 32) (256)) *%ri-table*))

(defun %ri-crc (data)
  (declare (type (simple-array (unsigned-byte 8) (*)) data))
  (reduce #'(lambda (c d) (logxor (aref *%ri-table* (logand (logxor c d) #xff)) (ash c -8))) data :initial-value #xffffffff))

(defun %ri-crc-hand (data)
  (declare (type (simple-array (unsigned-byte 8) (*)) data))
  (let ((c #xffffffff)) (dotimes (i (length data) c) (setq c (logxor (aref *%ri-table* (logand (logxor c (aref data i)) #xff)) (ash c -8))))))

(defun %ri-bytes (thunk)
  (funcall thunk)
  (min-allocated-bytes-logged thunk 3))

(defvar *%ri-data* (let ((v (make-array 100000 :element-type '(unsigned-byte 8)))) (dotimes (i 100000) (setf (aref v i) (mod (* i 7) 256))) v))

(deftest-compiled-only reduce-inline.no-allocation
  (< (%ri-bytes (lambda () (%ri-crc *%ri-data*))) 20000)
  t)

(deftest reduce-inline.values
  (list (= (%ri-crc *%ri-data*) (%ri-crc-hand *%ri-data*))
        (%ri-crc (make-array 0 :element-type '(unsigned-byte 8)))
        (%ri-crc (make-array 1 :element-type '(unsigned-byte 8) :initial-element 255)))
  (t #xffffffff #x00ffffff))

(defun %ri-sum (seq) (reduce #'(lambda (a b) (+ a (* b b))) seq :initial-value 0))
(defun %ri-cons (seq) (reduce #'(lambda (acc x) (declare (list acc)) (cons x acc)) seq :initial-value nil))
(defun %ri-str (s) (reduce #'(lambda (n ch) (+ (* n 31) (char-code ch))) s :initial-value 7))

(deftest reduce-inline.sequences
  (let ((fp (make-array 5 :fill-pointer 3 :adjustable t :initial-contents '(1 2 3 4 5))))
    (list (%ri-sum '(1 2 3)) (%ri-sum #(1 2 3)) (%ri-sum nil) (%ri-sum #()) (%ri-sum fp)
          (%ri-cons '(1 2 3)) (%ri-cons #(1 2 3)) (%ri-str "abc") (%ri-str "") (%ri-sum (make-array 2 :element-type 'bit :initial-contents '(1 0)))))
  (14 14 0 0 14 (3 2 1) (3 2 1) 304891 7 1))

(deftest reduce-inline.order-and-errors
  (let ((log nil))
    (flet ((note (x) (push x log) x))
      (list (reduce #'(lambda (a b) (+ a b)) (note #(1 2 3)) :initial-value (note 10))
            (mapcar (lambda (x) (if (vectorp x) (coerce x (quote list)) x)) (reverse log))
            (handler-case (reduce #'(lambda (a b) (+ a b)) #(1 :x) :initial-value 0) (error () :error))
            (handler-case (reduce #'(lambda (a b) (+ a b)) 5 :initial-value 0) (error () :error)))))
  (16 ((1 2 3) 10) :error :error))

(deftest reduce-inline.not-the-simple-form
  (list (reduce #'(lambda (a b) (+ a b)) #(1 2 3))
        (reduce #'+ #(1 2 3) :initial-value 10)
        (reduce #'(lambda (a b) (- a b)) #(1 2 3) :initial-value 10 :from-end t)
        (reduce #'(lambda (a b) (+ a b)) #(1 2 3) :initial-value 0 :key #'1+))
  (6 16 -8 9))
