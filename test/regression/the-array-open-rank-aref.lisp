;;; (AREF (THE (ARRAY et *) V) i...) and its SETF read and store the element raw, as (THE (ARRAY et (*)) V)
;;; does: the rank the declaration leaves open is the number of subscripts, and an array of another rank,
;;; a non-simple vector, or one of another element type takes the generic access or the THE's TYPE-ERROR.

(setf dotcl:*save-sil* t)
(deftype taor-octet () '(unsigned-byte 8))

;; A naive UTF-8 encoder over a preallocated array, the shape of a library's string encoder.
(defun taor-encode (codes)
  (declare (type list codes))
  (let ((octets (make-array (* 4 (length codes)) :element-type 'taor-octet))
        (j 0))
    (declare (fixnum j))
    (dolist (code0 codes)
      (let ((code code0)) (declare (type (integer 0 #x10ffff) code))
      (macrolet ((put (form) `(progn (setf (aref (the (array taor-octet *) octets) j) ,form) (incf j))))
        (cond ((< code #x80) (put code))
              ((< code #x800) (put (logior #xc0 (ash code -6))) (put (logior #x80 (logand code #x3f))))
              ((< code #x10000)
               (put (logior #xe0 (ash code -12))) (put (logior #x80 (logand (ash code -6) #x3f)))
               (put (logior #x80 (logand code #x3f))))
              (t (put (logior #xf0 (ash code -18))) (put (logior #x80 (logand (ash code -12) #x3f)))
                 (put (logior #x80 (logand (ash code -6) #x3f))) (put (logior #x80 (logand code #x3f))))))))
    (coerce (subseq octets 0 j) 'list)))

(defun taor-sum (v n)
  (declare (fixnum n))
  (let ((s 0))
    (declare (fixnum s))
    (dotimes (i n s) (incf s (aref (the (array taor-octet *) v) i)))))

(defun taor-store (v i x) (setf (aref (the (array taor-octet *) v) i) x))
(defun taor-ref2 (v i j) (aref (the (array taor-octet *) v) i j))
(defun taor-ref (v i) (aref (the (array taor-octet *) v) i))

(deftest the-array-open-rank-aref.encode-boundaries
  (list (taor-encode nil)
        (taor-encode '(0 127))
        (taor-encode '(128 #x7ff))
        (taor-encode '(#x800 #xffff))
        (taor-encode '(#x10000 #x10ffff))
        (taor-encode '(#xd800 #xdfff))
        (taor-encode '(#x3042 #xe9 97)))
  (nil (0 127) (#xc2 #x80 #xdf #xbf) (#xe0 #xa0 #x80 #xef #xbf #xbf)
   (#xf0 #x90 #x80 #x80 #xf4 #x8f #xbf #xbf) (#xed #xa0 #x80 #xed #xbf #xbf)
   (#xe3 #x81 #x82 #xc3 #xa9 97)))

(deftest the-array-open-rank-aref.kinds-of-vector
  (let ((simple (make-array 4 :element-type 'taor-octet :initial-element 3))
        (fp (make-array 6 :element-type 'taor-octet :fill-pointer 2 :initial-element 3))
        (adj (make-array 4 :element-type 'taor-octet :adjustable t :initial-element 3))
        (disp (make-array 3 :element-type 'taor-octet :displaced-to (make-array 8 :element-type 'taor-octet :initial-element 3))))
    (list (taor-sum simple 4) (taor-sum fp 4) (taor-sum adj 4) (taor-sum disp 3)
          (progn (taor-store fp 5 9) (taor-ref fp 5))
          (progn (taor-store adj 0 7) (taor-ref adj 0))
          (progn (taor-store disp 2 8) (taor-ref disp 2))
          (progn (adjust-array adj 10) (taor-store adj 9 5) (taor-ref adj 9))))
  (12 12 12 9 9 7 8 5))

(deftest the-array-open-rank-aref.errors
  (flet ((err (thunk) (handler-case (progn (funcall thunk) :none) (type-error () :type-error) (error () :error))))
    (let ((v (make-array 4 :element-type 'taor-octet :initial-element 1)))
      (list (err (lambda () (taor-store v 4 1)))
            (err (lambda () (taor-store v -1 1)))
            (err (lambda () (taor-store v 0 256)))
            (err (lambda () (taor-store v 0 -1)))
            (err (lambda () (taor-ref v 4)))
            (err (lambda () (taor-ref (make-array 4 :element-type '(unsigned-byte 16)) 0)))
            (err (lambda () (taor-ref (make-array 4) 0)))
            (err (lambda () (taor-ref "abcd" 0)))
            (err (lambda () (taor-ref nil 0)))
            (err (lambda () (taor-ref (make-array '(2 2) :element-type 'taor-octet :initial-element 1) 0)))
            (taor-ref2 (make-array '(2 2) :element-type 'taor-octet :initial-contents '((1 2) (3 4))) 1 0)
            (taor-store v 3 255))))
  (:type-error :type-error :type-error :type-error :type-error :type-error :type-error :type-error :type-error :error 3 255))

(deftest-compiled-only the-array-open-rank-aref.raw-access
  (flet ((count-of (needle fn) (let ((s (%flat-text (dotcl:function-sil fn))) (n 0) (p 0))
                                 (loop (let ((q (search needle s :start2 p))) (if q (setf n (1+ n) p (1+ q)) (return n)))))))
    (list (> (count-of "ArefSetNumL" #'taor-encode) 6) (count-of "Runtime.ArefSetL" #'taor-encode)
          (count-of "Runtime.ArefL" #'taor-sum) (> (count-of "ArefNumL" #'taor-sum) 0)))
  (t 0 0 t))

(setf dotcl:*save-sil* nil)
