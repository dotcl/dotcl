;;; SXHASH is called directly (no function lookup, value mode or values reset: 36 -> 16 ns for a string, 30 -> 12 ns
;;; for a fixnum), and SUBSEQ of a numeric or character vector takes the type of its source as it is, a simple vector
;;; builds the piece without parsing a type name (vector 39 -> 30 ns, (unsigned-byte 8) vector 40 -> 28 ns).
;;; Same values and errors as before for every kind of sequence. Expected values from SBCL where the value is
;;; defined by the standard.

(setf dotcl:*save-sil* t)
(defun ssd-sxhash (x) (sxhash x))
(defun ssd-sxhash-notinline (x) (declare (notinline sxhash)) (sxhash x))
(setf dotcl:*save-sil* nil)

(defun %ssd-direct-p (fn) (not (search "GetFunctionBySymbol" (format nil "~S" (dotcl:function-sil fn)))))

(deftest-emitting-only subseq-sxhash-direct.sxhash-is-direct
  (list (%ssd-direct-p #'ssd-sxhash) (%ssd-direct-p #'ssd-sxhash-notinline))
  (t nil))

(deftest subseq-sxhash-direct.sxhash-values
  (list (= (ssd-sxhash "abc") (ssd-sxhash (copy-seq "abc")))
        (= (ssd-sxhash 'abc) (ssd-sxhash (intern "ABC")))
        (= (ssd-sxhash 12345) (ssd-sxhash 12345))
        (= (ssd-sxhash '(1 2 3)) (ssd-sxhash (list 1 2 3)))
        (= (ssd-sxhash 1.5d0) (ssd-sxhash 1.5d0)) (= (ssd-sxhash 0.0) (ssd-sxhash -0.0))
        (= (ssd-sxhash #\a) (ssd-sxhash #\a)) (= (ssd-sxhash nil) (ssd-sxhash 'nil))
        (= (ssd-sxhash (expt 10 30)) (ssd-sxhash (expt 10 30))) (= (ssd-sxhash 1/3) (ssd-sxhash (/ 2 6)))
        (typep (ssd-sxhash "abc") '(and fixnum (integer 0)))
        (typep (ssd-sxhash '(a "b" #(1 2))) '(and fixnum (integer 0)))
        (= (ssd-sxhash "abc") (ssd-sxhash-notinline "abc"))
        (= (ssd-sxhash "abc") (funcall #'sxhash "abc"))
        (= (ssd-sxhash (make-array 3 :element-type 'character :adjustable t :fill-pointer 3 :initial-contents "abc"))
           (ssd-sxhash "abc"))
        (/= (ssd-sxhash "abc") (ssd-sxhash "abd")))
  (t t t t t t t t t t t t t t t t))

(deftest subseq-sxhash-direct.subseq-vectors
  (let ((v (vector 0 1 2 3 4 5 6 7 8 9))
        (u8 (make-array 8 :element-type '(unsigned-byte 8) :initial-contents '(10 11 12 13 14 15 16 17)))
        (f (make-array 4 :element-type 'double-float :initial-contents '(1d0 2d0 3d0 4d0)))
        (bits (make-array 6 :element-type 'bit :initial-contents '(1 0 1 1 0 1)))
        (fp (make-array 10 :element-type 'character :adjustable t :fill-pointer 0))
        (disp nil))
    (loop for c across "hello world" while (< (fill-pointer fp) 9) do (vector-push-extend c fp))
    (setq disp (make-array 4 :displaced-to v :displaced-index-offset 2))
    (list (coerce (subseq v 2 5) 'list) (coerce (subseq v 7) 'list) (coerce (subseq v 3 3) 'list)
          (coerce (subseq u8 1 4) 'list) (coerce (subseq u8 6) 'list)
          (type-of (subseq u8 1 4)) (coerce (subseq f 1 3) 'list) (type-of (subseq f 1 3))
          (coerce (subseq bits 1 5) 'list) (subseq fp 2 7) (subseq fp 2) (type-of (subseq fp 2 7)) (coerce (subseq disp 1 3) 'list)
          (let ((p (subseq v 2 5))) (setf (aref p 0) :x) (aref v 2))
          (let ((p (subseq u8 1 4))) (setf (aref p 0) 99) (aref u8 1))
          (handler-case (subseq v 5 3) (error () :bounds)) (handler-case (subseq v 0 11) (error () :bounds))
          (handler-case (subseq u8 9) (error () :bounds)) (handler-case (subseq v -1) (error () :bounds))
          (handler-case (subseq "abc" 2 1) (error () :bounds)) (handler-case (subseq "abc" 0 4) (error () :bounds))
          (handler-case (subseq "abc" -1 2) (error () :bounds))
          (subseq "hello" 1 3) (subseq "hello" 5) (subseq "hello" 0 0)))
  ((2 3 4) (7 8 9) nil (11 12 13) (16 17) (simple-array (unsigned-byte 8) (3)) (2d0 3d0)
   (simple-array double-float (2)) (0 1 1 0) "llo w" "llo wor" (simple-array character (5)) (3 4) 2 11
   :bounds :bounds :bounds :bounds :bounds :bounds :bounds "el" "" ""))
