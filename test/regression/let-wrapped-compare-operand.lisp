;;; A LET around an operand of a 3-argument comparison, whose variables are each read once, is
;;; compiled as its body with the inits in place; every other shape keeps its meaning.

(deftype %lwc-u8 () '(unsigned-byte 8))

(defun %lwc-count (v)
  (declare (type (simple-array %lwc-u8 (*)) v))
  (let ((acc 0))
    (declare (fixnum acc))
    (dotimes (i (length v) acc)
      (when (< #x7f (let ((w v) (j i)) (aref w j)) #xc0) (incf acc)))))

(deftest let-wrapped-compare.aref-count
  (let ((v (make-array 256 :element-type '(unsigned-byte 8))))
    (dotimes (i 256) (setf (aref v i) i))
    (%lwc-count v))
  64)

(deftest let-wrapped-compare.body-not-fixnum
  (list (< 1 (let ((x 2.5d0)) (* x 1)) 3)
        (< 1 (let ((x 5/2)) x) 3)
        (< 1 (let ((x (expt 10 30))) x) (expt 10 31))
        (< 0 (let ((x most-positive-fixnum)) (+ x 1)) (expt 2 70)))
  (t t t t))

(deftest let-wrapped-compare.read-twice
  (let ((a (vector 5 6 7)) (n 0))
    (list (< 0 (let ((j (progn (incf n) 1))) (+ (aref a j) (aref a j))) 20) n))
  (t 1))

(deftest let-wrapped-compare.shadowing
  (let ((i 1) (w 99))
    (list (< 0 (let ((i 2) (w (vector 10 20 30))) (aref w i)) 31)
          (< 0 (let* ((i 0) (i (1+ i))) (+ i i)) 3)
          i w))
  (t t 1 99))

(deftest let-wrapped-compare.declare
  (let ((v (make-array 4 :initial-contents '(1 2 3 4))))
    (list (< 0 (let ((j 2)) (declare (fixnum j)) (aref v j)) 4)
          (< 0 (let ((j 2)) (declare (ignorable j)) 5) 4)))
  (t nil))

(deftest let-wrapped-compare.nested
  (let ((v (vector 1 2 3 4)))
    (list (< 0 (let ((a v)) (let ((j 3)) (aref a j))) 5)
          (< 0 (let ((a v)) (let ((j 3)) (aref a j))) 4)))
  (t nil))

(deftest let-wrapped-compare.index-side-effect
  (let ((v (vector 10 20 30)) (k 0) (log '()))
    (list (< 0 (let ((w v)) (aref w (progn (push :i log) (incf k)))) 25)
          k (reverse log)
          (< 0 (let ((w (progn (push :w log) v)) (j (progn (push :j log) 2))) (aref w j)) 31)
          (reverse log)))
  (t 1 (:i) t (:i :w :j)))

(deftest let-wrapped-compare.array-changed-before-read
  (let ((v (vector 1 2 3)))
    (< 0 (let ((x (aref v 0))) (setf (aref v 0) 100) x) 2))
  t)

(deftest let-wrapped-compare.out-of-bounds-signals
  (let ((v (vector 1 2 3)))
    (handler-case (< 0 (let ((w v) (j 7)) (aref w j)) 9)
      (error () :error)))
  :error)

;;; The compiled form has no generic comparison call: a LET whose body is the variable of an
;;; AREF init, and one whose body reads the array, both fold to the typed comparison.
(setf dotcl:*save-sil* t)

(defun %lwc-let-lt (w n)
  (declare (type (simple-array (unsigned-byte 8) (*)) w) (type fixnum n))
  (let ((c 0)) (declare (type fixnum c))
    (dotimes (j n) (when (< #x7f (let ((x (aref w (logand j 15)))) x) #xc0) (incf c))) c))
(defun %lwc-let-le (w n)
  (declare (type (simple-array (unsigned-byte 8) (*)) w) (type fixnum n))
  (let ((c 0)) (declare (type fixnum c))
    (dotimes (j n) (when (<= #x7f (let ((x (aref w (logand j 15)))) x) #xc0) (incf c))) c))
(defun %lwc-let-eq (w n)
  (declare (type (simple-array (unsigned-byte 8) (*)) w) (type fixnum n))
  (let ((c 0)) (declare (type fixnum c))
    (dotimes (j n) (when (= 129 (let ((x (aref w (logand j 15)))) x) 129) (incf c))) c))
(defun %lwc-let-body-aref (w n)
  (declare (type (simple-array (unsigned-byte 8) (*)) w) (type fixnum n))
  (let ((c 0)) (declare (type fixnum c))
    (dotimes (j n) (when (< #x7f (let ((a w) (k (logand j 15))) (aref a k)) #xc0) (incf c))) c))

(defun %lwc-generic-calls (fn)
  (let ((s (format nil "~a" (dotcl:function-sil fn))) (k 0))
    (dolist (needle '("Runtime.LessThan" "Runtime.LessEqual" "Runtime.NumEqual"))
      (let ((p 0))
        (loop (let ((q (search needle s :start2 p)))
                (if q (progn (incf k) (setq p (+ q 1))) (return))))))
    k))

(deftest let-wrapped-compare.sil-no-generic-lt
  (%lwc-generic-calls #'%lwc-let-lt) 0)
(deftest let-wrapped-compare.sil-no-generic-le
  (%lwc-generic-calls #'%lwc-let-le) 0)
(deftest let-wrapped-compare.sil-no-generic-eq
  (%lwc-generic-calls #'%lwc-let-eq) 0)

(deftest let-wrapped-compare.counts
  (let ((w (make-array 16 :element-type '(unsigned-byte 8)
                          :initial-contents '(0 130 200 150 10 129 255 191 128 5 190 192 127 128 140 3))))
    (list (%lwc-let-lt w 16) (%lwc-let-le w 16) (%lwc-let-eq w 16) (%lwc-let-body-aref w 16)))
  (8 10 1 8))
