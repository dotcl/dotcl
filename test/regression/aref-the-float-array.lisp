;;; (AREF (THE (SIMPLE-ARRAY DOUBLE-FLOAT (*)) V) I), and the SINGLE-FLOAT and 2-D / 3-D forms, read the
;;; element as a raw float, as the same read on a declared variable does, instead of building
;;; a boxed float per element through the generic AREF. The values and the errors are the generic ones.

(setf dotcl:*save-sil* t)

(defun %atf-count (fn text)
  (let ((s (%flat-text (dotcl:function-sil fn))) (n 0) (p 0))
    (loop (let ((q (search text s :start2 p)))
            (unless q (return n))
            (incf n)
            (setf p (1+ q))))))

(defun %atf-d (v i) (aref (the (simple-array double-float (*)) v) i))
(defun %atf-s (v i) (aref (the (simple-array single-float (*)) v) i))
(defun %atf-dsum (v)
  (let ((s 0d0)) (declare (type double-float s))
    (dotimes (i (length v) s) (incf s (aref (the (simple-array double-float (*)) v) i)))))
(defun %atf-ssum (v)
  (let ((s 0f0)) (declare (type single-float s))
    (dotimes (i (length v) s) (incf s (aref (the (simple-array single-float (*)) v) i)))))
(defun %atf-d2 (m i j) (aref (the (simple-array double-float (* *)) m) i j))
(defun %atf-d3 (m i j k) (aref (the (simple-array double-float (* * *)) m) i j k))
(defun %atf-dset (v i x) (setf (aref (the (simple-array double-float (*)) v) i) x))
(defun %atf-generic (v i) (aref v i))

(defmacro %atf-try (form) `(handler-case ,form (error () :error)))

(deftest-compiled-only aref-the-float-array.emitted
  (list (%atf-count #'%atf-dsum "ArefL") (%atf-count #'%atf-ssum "ArefL")
        (%atf-count #'%atf-dsum "AddDoubleObj") (%atf-count #'%atf-ssum "SingleFloat.Box"))
  (0 0 0 1))

(deftest aref-the-float-array.reads
  (let ((d (make-array 4 :element-type 'double-float :initial-contents '(1.5d0 -2.25d0 0d0 1d300)))
        (s (make-array 4 :element-type 'single-float :initial-contents '(1.5f0 -2.25f0 0f0 1f30))))
    (list (%atf-d d 0) (%atf-d d 1) (%atf-d d 2) (%atf-d d 3)
          (%atf-s s 0) (%atf-s s 1) (%atf-s s 2) (%atf-s s 3)
          (%atf-dsum d) (%atf-ssum (make-array 3 :element-type 'single-float :initial-element 0.5f0))))
  (1.5d0 -2.25d0 0d0 1d300 1.5f0 -2.25f0 0f0 1f30 1d300 1.5f0))

(deftest aref-the-float-array.same-as-generic
  (let ((d (make-array 50 :element-type 'double-float)) (s (make-array 50 :element-type 'single-float)))
    (dotimes (i 50) (setf (aref d i) (* 1.25d0 i) (aref s i) (* 0.5f0 i)))
    (and (loop for i below 50 always (eql (%atf-d d i) (%atf-generic d i)))
         (loop for i below 50 always (eql (%atf-s s i) (%atf-generic s i)))))
  t)

(deftest aref-the-float-array.multi-dimensional
  (let ((m (make-array '(2 3) :element-type 'double-float :initial-contents '((1d0 2d0 3d0) (4d0 5d0 6d0))))
        (c (make-array '(2 2 2) :element-type 'double-float :initial-element 7.5d0)))
    (setf (aref c 1 1 1) 9d0)
    (list (%atf-d2 m 0 0) (%atf-d2 m 1 2) (%atf-d3 c 0 0 0) (%atf-d3 c 1 1 1)
          (%atf-try (%atf-d2 m 2 0)) (%atf-try (%atf-d2 m 0 3))))
  (1d0 6d0 7.5d0 9d0 :error :error))

(deftest aref-the-float-array.bounds
  (let ((d (make-array 3 :element-type 'double-float :initial-element 1d0)))
    (list (%atf-try (%atf-d d 3)) (%atf-try (%atf-d d -1)) (%atf-try (%atf-d d 1.5)) (%atf-try (%atf-d d nil))
          (%atf-try (%atf-d (make-array 0 :element-type 'double-float) 0))))
  (:error :error :error :error :error))

(deftest aref-the-float-array.wrong-operand
  ;; A false THE: another element type, another kind of object. Above safety 0 THE checks it.
  (list (%atf-try (%atf-d (make-array 3 :element-type 'single-float :initial-element 1f0) 0))
        (%atf-try (%atf-s (make-array 3 :element-type 'double-float :initial-element 1d0) 0))
        (%atf-try (%atf-d (make-array 3 :initial-element 1d0) 0))
        (%atf-try (%atf-d (list 1d0) 0)) (%atf-try (%atf-d 'sym 0)) (%atf-try (%atf-d nil 0))
        (%atf-try (%atf-d (make-array 3 :element-type 'fixnum :initial-element 1) 0))
        (%atf-try (%atf-d "abc" 0)))
  (:error :error :error :error :error :error :error :error))

(deftest aref-the-float-array.write
  (let ((d (make-array 3 :element-type 'double-float :initial-element 0d0)))
    (list (%atf-dset d 1 2.5d0) (%atf-d d 1) (%atf-try (%atf-dset d 1 "x")) (%atf-try (%atf-dset d 3 1d0))
          (%atf-try (%atf-dset d 2 3)) (%atf-dset d 2 3d0) (coerce d (quote list))))
  (2.5d0 2.5d0 :error :error :error 3d0 (0d0 2.5d0 3d0)))
