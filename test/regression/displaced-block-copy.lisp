;;; REPLACE, SUBSEQ, COPY-SEQ, CONCATENATE and (SETF SUBSEQ) on vectors displaced to a general vector
;;; copy blocks of the underlying array instead of one element at a time.

(defun %dbc-hits () (dotnet:static "DotCL.Runtime" "SeqBlockCopyHits"))

(defun %dbc-make ()
  (let* ((big (make-array 1000))
         (d (make-array 100 :displaced-to big :displaced-index-offset 200))
         (e (make-array 100 :displaced-to big :displaced-index-offset 600)))
    (dotimes (i 1000) (setf (aref big i) i))
    (values big d e)))

(defmacro %dbc-hit-delta (&body body)
  `(let ((h0 (%dbc-hits))) ,@body (- (%dbc-hits) h0)))

(deftest displaced-block-copy.replace
  (multiple-value-bind (big d e) (%dbc-make)
    (let ((delta (%dbc-hit-delta (replace e d))))
      (list (> delta 0) (aref big 600) (aref big 699) (aref big 700) (aref big 599))))
  (t 200 299 700 599))

(deftest displaced-block-copy.replace-offsets-and-overlap
  (multiple-value-bind (big d e) (%dbc-make)
    (declare (ignore e))
    (let ((delta (%dbc-hit-delta (replace d d :start1 10 :start2 0 :end2 50))))
      (list (> delta 0) (aref big 209) (aref big 210) (aref big 259) (aref big 260)
            (coerce (replace (make-array 5 :initial-element 0) d :start2 95) (quote list)))))
  (t 209 200 249 260 (295 296 297 298 299)))

(deftest displaced-block-copy.subseq-copy-seq
  (multiple-value-bind (big d e) (%dbc-make)
    (declare (ignore big e))
    (let (s c)
      (let ((delta (%dbc-hit-delta (setq s (subseq d 5 8)) (setq c (copy-seq d)))))
        (list (> delta 1) (coerce s (quote list)) (length c) (aref c 0) (aref c 99) (simple-vector-p c)))))
  (t (205 206 207) 100 200 299 t))

(deftest displaced-block-copy.concatenate-and-setf-subseq
  (multiple-value-bind (big d e) (%dbc-make)
    (declare (ignore big))
    (let (v)
      (let ((delta (%dbc-hit-delta (setq v (concatenate 'vector d e)) (setf (subseq e 0 3) (subseq d 0 3)))))
        (list (> delta 1) (length v) (aref v 0) (aref v 99) (aref v 100) (aref v 199) (aref e 0) (aref e 3)))))
  (t 200 200 299 600 699 200 603))

(deftest displaced-block-copy.chain-and-bounds
  (let* ((big (make-array 50 :initial-element 0))
         (a (make-array 30 :displaced-to big :displaced-index-offset 10))
         (b (make-array 10 :displaced-to a :displaced-index-offset 5)))
    (dotimes (i 10) (setf (aref b i) (1+ i)))
    (list (aref big 15) (aref big 24) (aref big 25) (coerce (subseq b 2 4) 'list)
          (handler-case (subseq b 5 11) (error () :error))
          (handler-case (replace b a :start2 25 :end2 31) (error () :error))))
  (1 10 0 (3 4) :error :error))
