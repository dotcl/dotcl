;;; VECTOR-PUSH-EXTEND stores into a general vector's element array without the array-covariance check of a reference store.
;;; Same results: the returned index, growth, the fill pointer, element types, and the error for a vector without one.

(deftest vector-extend-store.general
  (let ((v (make-array 0 :adjustable t :fill-pointer 0)) (idx nil))
    (dotimes (i 100) (push (vector-push-extend (if (evenp i) i (list i)) v) idx))
    (list (length v) (aref v 0) (aref v 1) (aref v 99) (car idx) (car (last idx)) (fill-pointer v) (>= (array-dimension v 0) 100)))
  (100 0 (1) (99) 99 0 100 t))

(deftest vector-extend-store.typed-and-extension
  (let ((s (make-array 0 :adjustable t :fill-pointer 0 :element-type 'character))
        (b (make-array 2 :adjustable t :fill-pointer 0 :element-type '(unsigned-byte 8)))
        (d (make-array 1 :adjustable t :fill-pointer 0 :element-type 'double-float))
        (w (make-array 1 :adjustable t :fill-pointer 0)))
    (dotimes (i 5) (vector-push-extend #\a s))
    (dotimes (i 5) (vector-push-extend i b 7))
    (dotimes (i 3) (vector-push-extend (float i 1d0) d))
    (vector-push-extend 'sym w 10)
    (vector-push-extend "str" w)
    (list (coerce s 'string) (coerce b 'list) (coerce d 'list) (coerce w 'list) (>= (array-dimension w 0) 2)))
  ("aaaaa" (0 1 2 3 4) (0.0d0 1.0d0 2.0d0) (sym "str") t))

(deftest vector-extend-store.errors
  (list (handler-case (vector-push-extend 1 (make-array 3)) (error () :error))
        (handler-case (vector-push-extend 1 (make-array 1 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)) (error () :error))
        (handler-case (vector-push-extend 300 (make-array 1 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)) (error () :error))
        (let ((v (make-array 2 :fill-pointer 2 :adjustable t :initial-element 0))) (vector-push-extend 5 v) (list (length v) (aref v 2))))
  (:error 0 :error (3 5)))
