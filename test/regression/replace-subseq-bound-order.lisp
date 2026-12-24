;;; (REPLACE A (SUBSEQ B ..) :START1 ..) copies B before the bound is evaluated.

(deftest replace-subseq-bound-order.side-effecting-start
  (let ((a (make-string 3 :initial-element #\.))
        (b (copy-seq "abc")))
    (replace a (subseq b 0 3) :start1 (progn (setf (char b 0) #\Z) 0)))
  "abc")

(deftest replace-subseq-bound-order.plain-bounds
  (let ((a (make-string 5 :initial-element #\.))
        (b (copy-seq "abc"))
        (s 1))
    (replace a (subseq b 0 3) :start1 s :end1 (+ s 2)))
  ".ab..")
