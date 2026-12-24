;;; FILL of a bit vector fills whole words as one block and masks the two partial words at the ends;
;;; every range, both bits, and what is not a bit keep the answer of the element loop.

(defun fbb-hits () (dotnet:static "DotCL.Runtime" "SeqFillBlockHits"))

(defun fbb-model (n init bit start end)
  (let ((l (make-list n :initial-element init)))
    (loop for i from start below end do (setf (nth i l) bit))
    l))

(defun fbb-check (n init bit start end)
  (let ((v (make-array n :element-type 'bit :initial-element init)) (h0 (fbb-hits)))
    (fill v bit :start start :end end)
    (list (equal (coerce v 'list) (fbb-model n init bit start end))
          (= 1 (- (fbb-hits) h0)))))

(deftest fill-bit.every-range-small
  (let ((bad nil))
    (dolist (n '(0 1 2 63 64 65 127 128 129 200))
      (dolist (init '(0 1))
        (dolist (bit '(0 1))
          (dolist (s (list 0 1 (min n 62) (min n 63) (min n 64) (min n 65) n))
            (dolist (e (list s (min n (1+ s)) (min n (+ s 63)) (min n (+ s 64)) (min n (+ s 65)) (min n (+ s 130)) n))
              (when (<= s e n)
                (unless (equal (fbb-check n init bit s e) '(t t))
                  (push (list n init bit s e) bad))))))))
    bad)
  nil)

(deftest fill-bit.whole-vector-and-large
  (let ((v (make-array 1000 :element-type 'bit :initial-element 0)))
    (fill v 1)
    (let ((a (count 1 v)))
      (fill v 0 :start 10 :end 990)
      (list a (count 1 v) (aref v 9) (aref v 10) (aref v 989) (aref v 990))))
  (1000 20 1 0 0 1))

(deftest fill-bit.not-a-bit
  (let ((v (make-array 70 :element-type 'bit :initial-element 0)))
    (list (handler-case (fill v 2) (error () :error))
          (handler-case (fill v -1) (error () :error))
          (handler-case (fill v nil) (error () :error))
          (handler-case (fill v 1 :start 60 :end 71) (error () :error))
          (count 1 v)))
  (:error :error :error :error 0))

(deftest fill-bit.fill-pointer-and-displaced
  (let* ((v (make-array 130 :element-type 'bit :initial-element 0 :fill-pointer 100 :adjustable t))
         (base (make-array 10 :element-type 'bit :initial-element 0))
         (d (make-array 4 :element-type 'bit :displaced-to base :displaced-index-offset 3))
         (h0 (fbb-hits)))
    (fill v 1)
    (let ((in (count 1 v)) (h1 (fbb-hits)))
      (setf (fill-pointer v) 130)
      (fill d 1)
      (list in (- h1 h0) (count 1 v) (coerce base 'list) (- (fbb-hits) h1))))
  (100 1 100 (0 0 0 1 1 1 1 0 0 0) 0))
