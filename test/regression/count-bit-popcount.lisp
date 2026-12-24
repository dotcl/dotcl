;;; COUNT of 0 or 1 in a bit vector counts whole words with a population count and masks the end words;
;;; other items, :test / :key / :from-end and displaced vectors keep their element-loop answers.

(defun cbp-hits () (dotnet:static "DotCL.Runtime" "SeqBitCountHits"))

(defun cbp-vec (n)
  (let ((v (make-array n :element-type 'bit :initial-element 0)))
    (dotimes (i n v) (when (zerop (mod (* i 7) 5)) (setf (aref v i) 1)))))

(defun cbp-model (v bit s e)
  (let ((c 0)) (loop for i from s below e do (when (eql (aref v i) bit) (incf c))) c))

(deftest count-bit.every-range
  (let ((bad nil))
    (dolist (n '(0 1 63 64 65 128 129 200))
      (let ((v (cbp-vec n)))
        (dolist (bit '(0 1))
          (dolist (s (list 0 1 (min n 63) (min n 64) (min n 65) n))
            (dolist (e (list s (min n (1+ s)) (min n (+ s 64)) (min n (+ s 65)) (min n (+ s 130)) n))
              (when (<= s e n)
                (let* ((h0 (cbp-hits)) (r (count bit v :start s :end e)))
                  (unless (and (= r (cbp-model v bit s e)) (= 1 (- (cbp-hits) h0)))
                    (push (list n bit s e r) bad)))))))))
    bad)
  nil)

(deftest count-bit.other-queries
  (let* ((v (cbp-vec 130)) (h0 (cbp-hits)))
    (list (count 2 v) (count -1 v) (count nil v) (count 1.0 v) (count 1 v :key #'identity)
          (count 1 v :test #'eql) (count 0 v :test-not #'eql) (count 1 v :from-end t)
          (count 1 (coerce v 'list))
          (count 1 v) (- (cbp-hits) h0)))
  (0 0 0 0 26 26 26 26 26 26 4))

(deftest count-bit.fill-pointer-and-displaced
  (let* ((v (make-array 130 :element-type 'bit :initial-element 1 :fill-pointer 70 :adjustable t))
         (base (make-array 10 :element-type 'bit :initial-element 0))
         (d (make-array 4 :element-type 'bit :displaced-to base :displaced-index-offset 3))
         (h0 (cbp-hits)))
    (setf (aref base 3) 1 (aref base 6) 1)
    (list (count 1 v) (count 0 v) (- (cbp-hits) h0) (count 1 d) (count 0 d) (- (cbp-hits) h0)))
  (70 0 2 2 2 2))
