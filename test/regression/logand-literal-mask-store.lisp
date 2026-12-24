;;; (LOGAND X MASK) with a literal non-negative MASK is an integer in [0, MASK] whatever X is (an X that is no
;;; integer is the error LOGAND signals): stored into an (unsigned-byte 8) array it is a raw store, with no
;;; boxing of the value and no range check of it. The encoders babel builds ((setf (aref octets i) (ldb (byte 8 0)
;;; <code or a call that handles the error>))) have this shape.

(declaim (notinline %lm-unknown))
(defun %lm-unknown (x) x)

(defparameter *lm-source*
  '(defun lm-store (dest i x)
     (declare (type (simple-array (unsigned-byte 8) (*)) dest) (fixnum i))
     (setf (aref dest i) (logand (let ((c (%lm-unknown x))) (if (eql c 7) 0 c)) 255))
     (setf (aref dest (1+ i)) (ldb (byte 8 0) (let ((c (%lm-unknown x))) (block done (if (eql c 7) (return-from done 0) c)))))
     dest))

(defun %lm-sil ()
  (let ((old dotcl:*save-sil*))
    (setf dotcl:*save-sil* t)
    (unwind-protect
         (progn (eval *lm-source*)
                (with-output-to-string (*standard-output*) (disassemble 'lm-store)))
      (setf dotcl:*save-sil* old))))

(deftest-compiled-only logand-literal-mask-store.no-range-check-or-generic-logand-of-the-store
  (let ((sil (%lm-sil)))
    (list (and (search "stelem-u1" sil) t)
          (and (search "CheckLongRange" sil) t)))
  (t nil))

(deftest logand-literal-mask-store.values
  (progn
    (eval *lm-source*)
    (let ((d (make-array 4 :element-type '(unsigned-byte 8) :initial-element 9)))
      (list (progn (lm-store d 0 300) (coerce d 'list))
            (progn (lm-store d 0 -1) (coerce d 'list))
            (progn (lm-store d 0 (+ (expt 2 70) 5)) (coerce d 'list))
            (progn (lm-store d 2 (- (expt 2 70) 1)) (coerce d 'list))
            (handler-case (lm-store d 0 1.5d0) (type-error () :type-error))
            (handler-case (lm-store d 0 'a) (type-error () :type-error))
            (handler-case (lm-store d 0 1/2) (type-error () :type-error)))))
  ((44 44 9 9) (255 255 9 9) (5 5 9 9) (5 5 255 255) :type-error :type-error :type-error))
