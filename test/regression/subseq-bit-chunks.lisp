;;; SUBSEQ of a bit vector that owns its storage is a copy of bit chunks; every start / end around the
;;; word edges is checked against an element model, and the piece is a fresh simple bit vector.

(defun sbc-hits () (dotnet:static "DotCL.Runtime" "SeqBitCopyHits"))

(defun sbc-vec (n)
  (let ((v (make-array n :element-type 'bit :initial-element 0)))
    (dotimes (i n v) (when (logbitp 0 (floor (* (+ i 9) 2654435761) 65536)) (setf (aref v i) 1)))))

(deftest subseq-bit.every-range
  (let ((bad nil) (v (sbc-vec 600)))
    (dolist (s '(0 1 5 63 64 65 128 300))
      (dolist (n '(0 1 2 63 64 65 127 128 129 191 192 193 256 300))
        (let* ((h0 (sbc-hits)) (r (subseq v s (+ s n)))
               (want (let ((x (make-array n :element-type 'bit)))
                       (dotimes (i n x) (setf (aref x i) (aref v (+ s i)))))))
          (unless (and (equal r want) (= (length r) n) (typep r 'simple-bit-vector)
                       (not (eq r v)) (= (- (sbc-hits) h0) 1))
            (push (list s n) bad)))))
    bad)
  nil)

(deftest subseq-bit.piece-is-independent-and-clean
  (let* ((v (make-array 130 :element-type 'bit :initial-element 1))
         (p (subseq v 3 70)))
    (setf (aref p 0) 0)
    (list (aref v 3) (count 1 p) (length p) (count 0 (subseq v 129)) (length (subseq v 130))
          (count 1 (subseq v 0 0))))
  (1 66 67 0 0 0))

(deftest subseq-bit.bounds-fill-pointer-displaced
  (let* ((v (make-array 130 :element-type 'bit :initial-element 1 :fill-pointer 70 :adjustable t))
         (base (make-array 20 :element-type 'bit :initial-element 0))
         (d (make-array 8 :element-type 'bit :displaced-to base :displaced-index-offset 4))
         (h0 (sbc-hits)))
    (setf (aref base 5) 1)
    (list (handler-case (subseq v 71) (error () :error))
          (handler-case (subseq v 5 4) (error () :error))
          (length (subseq v 60)) (count 1 (subseq v 60))
          (- (sbc-hits) h0)
          (subseq d 0 3) (- (sbc-hits) h0)))
  (:error :error 10 10 2 #*010 2))
