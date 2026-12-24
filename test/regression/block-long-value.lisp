;;; A BLOCK stored into an integer array, whose RETURN-FROMs leave from inside the body, is
;;; compiled for a raw int64: its value is never boxed and the store is the typed one. Every
;;; other shape of block (a closure returning from it, a return from an UNWIND-PROTECT cleanup,
;;; a return with no value, a value that is no integer) keeps its old meaning.

(setf dotcl:*save-sil* t)

(deftype %blv-vec () '(simple-array (unsigned-byte 32) (*)))

(defmacro %blv-bail (n) `(return-from blk (+ ,n 1000)))

(defun %blv-fill (d src)
  (declare (type %blv-vec d) (type (simple-array (unsigned-byte 8) (*)) src))
  (dotimes (i (length src))
    (let ((u (aref src i)))
      (setf (aref d i)
            (block blk
              (cond ((< u 128) u)
                    ((< u 192) (return-from blk 65533))
                    ((< u 224) (%blv-bail u))
                    (t (let ((x (+ u 1)))
                         (if (oddp x) (return-from blk (* x 2)) (+ x 3)))))))))
  d)

(defun %blv-closure (d)
  (declare (type %blv-vec d))
  (dotimes (i 4)
    (setf (aref d i)
          (block blk
            (funcall (lambda () (return-from blk (+ i 10))))
            99)))
  d)

(defun %blv-unwind (d)
  (declare (type %blv-vec d))
  (dotimes (i 4)
    (setf (aref d i)
          (block blk
            (unwind-protect (+ i 1)
              (when (= i 2) (return-from blk 77))))))
  d)

(defun %blv-nested (d)
  (declare (type %blv-vec d))
  (dotimes (i 6)
    (setf (aref d i)
          (block blk
            (block blk
              (when (< i 2) (return-from blk 5)))
            (if (< i 4) (return-from blk 6) 7))))
  d)

(defun %blv-novalue (d)
  (declare (type %blv-vec d))
  (setf (aref d 0) (block blk (when (> (length d) 0) (return-from blk)) 3))
  d)

(defun %blv-wrong (d x)
  (declare (type %blv-vec d))
  (setf (aref d 0) (block blk (if x (return-from blk x) 3)))
  d)

(deftest-compiled-only block-long-value.typed-store
  (let ((s (%flat-text (dotcl:function-sil #'%blv-fill))))
    (list (search "Runtime.ArefSetL" s)))
  (nil))

(deftest block-long-value.values
  (let ((d (make-array 8 :element-type '(unsigned-byte 32)))
        (src (make-array 8 :element-type '(unsigned-byte 8)
                         :initial-contents '(65 130 200 201 230 231 255 100))))
    (list (coerce (%blv-fill d src) 'list)))
  ((65 65533 1200 1201 462 235 259 100)))

(deftest block-long-value.other-shapes
  (let ((d (make-array 8 :element-type '(unsigned-byte 32))))
    (list (coerce (subseq (%blv-closure d) 0 4) 'list)
          (coerce (subseq (%blv-unwind d) 0 4) 'list)
          (coerce (subseq (%blv-nested d) 0 6) 'list)
          (handler-case (progn (%blv-novalue d) :stored) (type-error () :type-error))))
  ((10 11 12 13) (1 2 77 4) (6 6 6 6 7 7) :type-error))

(deftest block-long-value.errors
  (let ((d (make-array 8 :element-type '(unsigned-byte 32))))
    (list (handler-case (progn (%blv-wrong d 5) (aref d 0)) (error () :error))
          (handler-case (progn (%blv-wrong d "x") :stored) (type-error () :type-error))
          (handler-case (progn (%blv-wrong d -1) :stored) (error () :error))
          (handler-case (progn (%blv-wrong d (expt 2 40)) :stored) (error () :error))
          (handler-case (progn (%blv-wrong d (expt 2 70)) :stored) (error () :error))
          (handler-case (progn (%blv-wrong d 2.5) :stored) (error () :error))))
  (5 :type-error :error :error :error :error))
