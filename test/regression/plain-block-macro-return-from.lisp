;;; A BLOCK with no RETURN-FROM in its source is compiled without its binding where an int64 is
;;; wanted ((the (unsigned-byte 32) (block ...)), an arithmetic operand, ...). A macro (a MACROLET
;;; one, or a user macro) can still expand into (return-from NAME ...): the block is then compiled
;;; with its binding, as the ordinary BLOCK does.
;;;
;;; Bug: such a RETURN-FROM found no block ("return for unknown block") at run time.

(deftype %pbm-u32-vector () '(simple-array (unsigned-byte 32) (*)))
(deftype %pbm-u8-vector () '(simple-array (unsigned-byte 8) (*)))

(defun %pbm-decode (src dest)
  (declare (type %pbm-u8-vector src) (type %pbm-u32-vector dest))
  (loop for i fixnum from 0 below (length src)
        for u of-type (unsigned-byte 8) = (aref src i) do
        (macrolet ((give-up () '(return-from sb 7)))
          (setf (aref dest i) (the (unsigned-byte 32)
                                   (block sb (cond ((< u 128) u) (t (give-up))))))))
  dest)

(deftest plain-block-macro-return-from.the-around-block
  (coerce (%pbm-decode (make-array 3 :element-type '(unsigned-byte 8) :initial-contents '(65 200 3))
                       (make-array 3 :element-type '(unsigned-byte 32)))
          'list)
  (65 7 3))

(defmacro %pbm-bail (value) `(return-from sb ,value))

(defun %pbm-sum (n)
  (declare (fixnum n))
  (let ((total 0))
    (declare (fixnum total))
    (dotimes (i n)
      (incf total (the fixnum (block sb (if (evenp i) i (%pbm-bail 100))))))
    total))

(deftest plain-block-macro-return-from.user-macro-in-increment
  (list (%pbm-sum 4) (%pbm-sum 0))
  (202 0))
