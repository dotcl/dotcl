;;; REPLACE between two bit vectors copies 64-bit chunks at any bit offsets, forward or backward when
;;; the two are one vector; every offset pair around a word edge is checked against an element model.

(defun rbc-hits () (dotnet:static "DotCL.Runtime" "SeqBitCopyHits"))

(defun rbc-vec (n seed)
  (let ((v (make-array n :element-type 'bit :initial-element 0)))
    (dotimes (i n v) (when (logbitp 0 (floor (* (+ i seed) 2654435761) 65536)) (setf (aref v i) 1)))))

(defun rbc-model (dst src s1 e1 s2 e2)
  (let* ((n (min (- e1 s1) (- e2 s2))) (tmp (loop for i below n collect (aref src (+ s2 i))))
         (r (copy-seq dst)))
    (loop for i below n for x in tmp do (setf (aref r (+ s1 i)) x))
    r))

(deftest replace-bit.two-vectors
  (let ((bad nil) (src (rbc-vec 700 3)))
    (dolist (s1 '(0 1 5 63 64 65 128))
      (dolist (s2 '(0 1 7 63 64 65 128))
        (dolist (n '(0 1 2 63 64 65 127 128 129 191 192 193 256 513))
          (let* ((dst (rbc-vec 700 11)) (want (rbc-model dst src s1 (+ s1 n) s2 (+ s2 n))) (h0 (rbc-hits)))
            (replace dst src :start1 s1 :end1 (+ s1 n) :start2 s2 :end2 (+ s2 n))
            (unless (and (equal dst want) (= (- (rbc-hits) h0) (if (zerop n) 0 1))) (push (list s1 s2 n) bad))))))
    bad)
  nil)

(deftest replace-bit.one-vector-overlap
  (let ((bad nil))
    (dolist (s1 '(0 1 3 63 64 65 70 128))
      (dolist (s2 '(0 1 3 63 64 65 70 128))
        (dolist (n '(0 1 63 64 65 100 129 191 192 193 256 513))
          (let* ((v (rbc-vec 800 5)) (want (rbc-model v v s1 (+ s1 n) s2 (+ s2 n))))
            (replace v v :start1 s1 :end1 (+ s1 n) :start2 s2 :end2 (+ s2 n))
            (unless (equal v want) (push (list s1 s2 n) bad))))))
    bad)
  nil)

(deftest replace-bit.shorter-side-and-returns-target
  (let ((a (rbc-vec 100 1)) (b (rbc-vec 70 2)))
    (let ((r (replace a b)))
      (list (eq r a) (equal (subseq a 0 70) b) (equal (subseq a 70) (subseq (rbc-vec 100 1) 70)))))
  (t t t))

(deftest replace-bit.bad-bounds-and-other-shapes
  (let* ((a (rbc-vec 100 1)) (b (rbc-vec 70 2))
         (base (rbc-vec 20 4))
         (d (make-array 10 :element-type 'bit :displaced-to base :displaced-index-offset 3))
         (h0 (rbc-hits)))
    (list (handler-case (replace a b :start1 101) (error () :error))
          (handler-case (replace a b :start2 71) (error () :error))
          (handler-case (replace a b :end2 71) (error () :error))
          (progn (replace d b) (list (- (rbc-hits) h0) (equal (subseq base 3 13) (subseq b 0 10))
                                     (equal (subseq base 0 3) (subseq (rbc-vec 20 4) 0 3))))
          (progn (fill a 0) (replace a '(1 1 1) :start1 2) (subseq a 0 6))
          (progn (fill a 1) (replace a #*0000 :start1 90) (subseq a 90 96))))
  (:error :error :error (0 t t) #*001110 #*000011))
