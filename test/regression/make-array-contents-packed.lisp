;;; (make-array n :element-type T :initial-contents SEQ) with SEQ a string or a raw vector of the same
;;; kind copies the contents as a block; the result, the shape errors and the other sequence kinds are
;;; unchanged.

(deftest make-array-contents-packed.string
  (let* ((a (make-array 3 :element-type 'character :initial-contents "abc"))
         (acc (make-array 8 :element-type 'character :adjustable t :fill-pointer 0))
         (b (progn (vector-push-extend #\x acc) (vector-push-extend #\y acc)
                   (make-array (fill-pointer acc) :element-type 'character :initial-contents acc))))
    (setf (aref a 0) #\Z)
    (list (type-of a) (coerce a 'list) (coerce b 'list) (length b) (array-element-type b)
          (coerce (make-array 2 :element-type 'character :initial-contents '(#\p #\q)) 'list)))
  ((SIMPLE-ARRAY CHARACTER (3)) (#\Z #\b #\c) (#\x #\y) 2 CHARACTER (#\p #\q)))

(deftest make-array-contents-packed.integers
  (let* ((src (make-array 4 :element-type '(unsigned-byte 8) :initial-contents '(1 2 3 250)))
         (copy (make-array 4 :element-type '(unsigned-byte 8) :initial-contents src))
         (wide (make-array 4 :element-type '(unsigned-byte 16) :initial-contents src)))
    (setf (aref src 0) 99)
    (list (coerce copy 'list) (coerce wide 'list) (type-of copy) (type-of wide)))
  ((1 2 3 250) (1 2 3 250) (SIMPLE-ARRAY (UNSIGNED-BYTE 8) (4)) (SIMPLE-ARRAY (UNSIGNED-BYTE 16) (4))))

(deftest make-array-contents-packed.errors
  (list (handler-case (make-array 3 :element-type 'character :initial-contents "ab") (error () :error))
        (handler-case (make-array 2 :element-type '(unsigned-byte 8) :initial-contents (make-array 3 :element-type '(unsigned-byte 8))) (error () :error)))
  (:error :error))

(defun %mac-alloc (thunk)
  (funcall thunk)
  (min-allocated-bytes-logged thunk 3))

(deftest make-array-contents-packed.no-boxed-copy
  (let ((s (make-string 20000 :initial-element #\a)))
    (< (%mac-alloc (lambda () (make-array 20000 :element-type 'character :initial-contents s))) 100000))
  t)
