;; An array subscript (+ (* i n) k) of fixnum variables is computed with plain instructions when the variables are all in [0, 2^31)
;; (checked once), and by the overflow-checked path otherwise. The value at every size, the error for an index that is no index
;; and the products that do not fit an int64 must be as before.

(setf dotcl:*save-sil* t)

(defun %sis-ref (v i n k)
  (declare (type (simple-array fixnum (*)) v) (type fixnum i n k) (optimize (safety 1)))
  (aref v (+ (* i n) k)))

(defun %sis-ref-u (v i n k) (aref v (+ (* i n) k)))

(defun %sis-set (v i n k x)
  (declare (type (simple-array fixnum (*)) v) (type fixnum i n k x) (optimize (safety 1)))
  (setf (aref v (- (+ (* i n) k) 1)) x))

(defun %sis-vec ()
  (let ((v (make-array 64 :element-type 'fixnum)))
    (dotimes (i 64) (setf (aref v i) (* i 3)))
    v))

(defun %sis-outcome (f &rest args)
  (handler-case (apply f args)
    (error (e) (type-of e))))

(deftest spec-index-small-leaves.values
  (let ((v (%sis-vec)) (bad '()))
    (dolist (i '(0 1 3 7 -1 -3 (expt 2 31) 2147483647 2147483648 4294967296 4611686018427387903 -4611686018427387904))
      (let ((i (if (consp i) (eval i) i)))
        (dolist (n '(0 1 8 -1 8 2147483647 2147483648 4294967296 4611686018427387903))
          (dolist (k '(0 1 7 -2 2147483647 2147483648 4611686018427387903 -4611686018427387904))
            (let ((a (%sis-outcome #'%sis-ref v i n k))
                  (b (%sis-outcome #'%sis-ref-u v i n k)))
              (unless (equal a b) (push (list i n k a b) bad)))))))
    (let ((w1 (%sis-vec)) (w2 (%sis-vec)))
      (%sis-set w1 3 8 5 -77)
      (setf (aref w2 (- (+ (* 3 8) 5) 1)) -77)
      (list bad (equalp w1 w2) (%sis-ref v 3 8 5) (%sis-ref v 2147483648 0 9))))
  (nil t 87 27))

(defun %sis-count (needle fn)
  (let ((s (%flat-text (dotcl:function-sil fn))) (k 0) (p 0))
    (loop (let ((q (search needle s :start2 p)))
            (if q (progn (incf k) (setq p (+ q 1))) (return k))))))

(deftest-emitting-only spec-index-small-leaves.shape
  (list (plusp (%sis-count "SPMID" #'%sis-ref))
        (plusp (%sis-count "Runtime.MultiplyOrMin" #'%sis-ref)))
  (t t))
