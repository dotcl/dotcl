;;; (ELT SEQ I) and (SETF (ELT SEQ I) V) with a subscript declared FIXNUM take the subscript as a raw integer: a string, a
;;; one-dimensional vector or a list at an in-range index is read or stored directly, and every other case (an index out of
;;; range or negative, a vector with a fill pointer, a displaced or two-dimensional array, a value of the wrong type for
;;; the element) is decided by the general ELT as before. Expected values are SBCL's.

(defun %er-get (s i) (declare (type fixnum i)) (elt s i))
(defun %er-set (s i v) (declare (type fixnum i)) (setf (elt s i) v))
(defun %er-get-boxed (s i) (elt s i))
(defun %er-set-boxed (s i v) (setf (elt s i) v))

(defmacro %er-err (form) `(handler-case ,form (type-error () :type-error) (error () :other-error)))

(deftest elt-raw-index.string
  (let ((s (copy-seq "hello")))
    (list (%er-get s 0) (%er-get s 4) (%er-set s 1 #\a) s (%er-get s 1)
          (%er-err (%er-get s 5)) (%er-err (%er-get s -1)) (%er-err (%er-set s 5 #\z)) (%er-err (%er-set s 0 1))))
  (#\h #\o #\a "hallo" #\a :type-error :type-error :type-error :type-error))

(deftest elt-raw-index.base-string
  (let ((s (make-string 3 :element-type 'base-char :initial-element #\x)))
    (list (%er-get s 2) (%er-set s 0 #\y) s (%er-err (%er-get s 3))))
  (#\x #\y "yxx" :type-error))

(deftest elt-raw-index.simple-vector
  (let ((v (vector 1 2 3)))
    (list (%er-get v 0) (%er-get v 2) (%er-set v 1 :b) (coerce v (quote list)) (%er-err (%er-get v 3)) (%er-err (%er-set v -1 0))))
  (1 3 :b (1 :b 3) :type-error :type-error))

(deftest elt-raw-index.numeric-array
  (let ((v (make-array 4 :element-type '(unsigned-byte 8) :initial-element 7)))
    (list (%er-get v 3) (%er-set v 0 200) (%er-get v 0) (%er-err (%er-set v 1 300)) (%er-err (%er-get v 4))))
  (7 200 200 :type-error :type-error))

(deftest elt-raw-index.fill-pointer
  (let ((v (make-array 5 :adjustable t :fill-pointer 2 :initial-element 0)))
    (list (%er-get v 1) (%er-err (%er-get v 2)) (%er-set v 0 9) (%er-err (%er-set v 3 9)) (%er-get v 0)))
  (0 :type-error 9 :type-error 9))

(deftest elt-raw-index.displaced
  (let* ((base (vector 10 20 30 40 50)) (d (make-array 3 :displaced-to base :displaced-index-offset 1)))
    (list (%er-get d 0) (%er-set d 2 99) (%er-get base 3) (%er-err (%er-get d 3))))
  (20 99 99 :type-error))

(deftest elt-raw-index.list
  (let ((l (list 1 2 3)))
    (list (%er-get l 0) (%er-get l 2) (%er-set l 1 :b) l (%er-err (%er-get l 3)) (%er-err (%er-set l 3 0)) (%er-err (%er-get nil 0))))
  (1 3 :b (1 :b 3) :type-error :type-error :type-error))

(deftest elt-raw-index.not-a-sequence
  (list (%er-err (%er-get 5 0)) (%er-err (%er-get (make-array '(2 2)) 0)) (%er-err (%er-set 'a 0 1)))
  (:type-error :type-error :type-error))

(deftest elt-raw-index.boxed-index-unchanged
  (let ((s (copy-seq "abc")))
    (list (%er-get-boxed s 1) (%er-set-boxed s 0 #\z) s (%er-err (%er-get-boxed s 3)) (%er-err (%er-get-boxed s "x"))))
  (#\b #\z "zbc" :type-error :type-error))

(deftest elt-raw-index.evaluation-order
  (let ((log nil) (s (copy-seq "abc")))
    (setf (elt (progn (push :seq log) s) (progn (push :idx log) (the fixnum 1))) (progn (push :val log) #\q))
    (list (reverse log) s))
  ((:seq :idx :val) "aqc"))

(deftest elt-raw-index.string-with-fill-pointer
  (let ((s (make-array 5 :element-type 'character :adjustable t :fill-pointer 2 :initial-element #\a)))
    (list (%er-get s 1) (%er-err (%er-get s 2)) (%er-set s 0 #\z) (%er-get s 0) (%er-err (%er-set s 2 #\y)) (length s)))
  (#\a :type-error #\z #\z :type-error 2))
