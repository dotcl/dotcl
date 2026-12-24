;;; (logand 31 i) with the mask FIRST has the range of (logand i 31), [0, 31], even when I is a
;;; loop counter whose own range is far wider, so (ash (logand 31 i) 6) stays a raw int64 and the
;;; store into a (simple-array (unsigned-byte 32)) is the typed one, not the generic ArefSetL.

(setf dotcl:*save-sil* t)

(deftype %lmf-vec () '(simple-array (unsigned-byte 32) (*)))

(defun %lmf-first (d n)
  (declare (type %lmf-vec d) (fixnum n))
  (dotimes (i n) (setf (aref d i) (ash (logand 31 i) 6)))
  d)
(defun %lmf-second (d n)
  (declare (type %lmf-vec d) (fixnum n))
  (dotimes (i n) (setf (aref d i) (ash (logand i 31) 6)))
  d)
(defun %lmf-mixed (d n)
  (declare (type %lmf-vec d) (fixnum n))
  (dotimes (i n) (setf (aref d i) (logior (ash (logand 31 i) 6) (logxor i 128))))
  d)

(deftest-compiled-only logand-mask-first-range.typed-store
  (flet ((generic-store-p (fn) (search "Runtime.ArefSetL" (%flat-text (dotcl:function-sil fn)))))
    (list (generic-store-p #'%lmf-first) (generic-store-p #'%lmf-second) (generic-store-p #'%lmf-mixed)))
  (nil nil nil))

(deftest logand-mask-first-range.values
  (let ((d (make-array 300 :element-type '(unsigned-byte 32))))
    (list (progn (%lmf-first d 300) (list (aref d 0) (aref d 1) (aref d 31) (aref d 32) (aref d 299)))
          (progn (%lmf-second d 300) (list (aref d 0) (aref d 1) (aref d 31) (aref d 32) (aref d 299)))
          (progn (%lmf-mixed d 300) (list (aref d 0) (aref d 1) (aref d 31) (aref d 32) (aref d 299)))))
  ((0 64 1984 0 #.(ash (logand 31 299) 6))
   (0 64 1984 0 #.(ash (logand 31 299) 6))
   (128 #.(logior 64 129) #.(logior 1984 (logxor 31 128)) #.(logxor 32 128) #.(logior (ash (logand 31 299) 6) (logxor 299 128)))))

(deftest logand-mask-first-range.negative-and-wide-operands
  ;; the smaller maximum is chosen only when both operands are non-negative
  (flet ((f (x) (declare (fixnum x)) (logand 31 x))
         (g (x) (declare (fixnum x)) (logand x 31)))
    (list (f -1) (g -1) (f most-positive-fixnum) (f (expt 2 40)) (g 33)))
  (31 31 31 0 1))
