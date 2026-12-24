;;; (REPLACE a (SUBSEQ b s e) ...) between two distinct simple arrays copies from B in place:
;;; no copy of the subseq is made (nothing allocated for the big source). Same array, a list
;;; or a displaced array take the original path; the values are those of the plain call.

(defun %rsi-copy (a b s) (replace a (subseq b s) :start1 2))
(defun %rsi-copy-the (a b s) (replace a (the (simple-array character (*)) (subseq b s)) :start1 2))
(defun %rsi-copy-end (a b s e) (replace a (subseq b s e) :start1 1 :end1 4))
(defun %rsi-order (log)
  (replace (progn (push :a log) (make-string 6 :initial-element #\-))
           (progn (push :b log) (subseq (progn (push :src log) "abcdef") (progn (push :s log) 1)))
           :start1 (progn (push :k log) 0)))

(deftest replace-subseq-in-place.values
  (list (%rsi-copy (make-string 6 :initial-element #\-) "abcdefgh" 3)
        (%rsi-copy-the (make-string 6 :initial-element #\-) "abcdefgh" 5)
        (%rsi-copy-end (make-string 6 :initial-element #\-) "abcdefgh" 2 4)
        (coerce (%rsi-copy (vector 1 2 3 4 5) (vector 9 8 7 6) 1) (quote list))
        (%rsi-copy (list 1 2 3 4 5) (list 9 8 7 6) 1))
  ("--defg" "--fgh-" "-cd---" (1 2 8 7 6) (1 2 8 7 6)))

(deftest replace-subseq-in-place.same-array-keeps-copy-semantics
  (let ((s (copy-seq "abcdef")))
    (%rsi-copy s s 0)
    s)
  "ababcd")

(deftest replace-subseq-in-place.evaluation-order
  (let ((log '()))
    (replace (progn (push :a log) (make-string 6 :initial-element #\-))
             (subseq (progn (push :src log) "abcdef") (progn (push :s log) 1))
             :start1 (progn (push :k log) 0))
    (reverse log))
  (:a :src :s :k))

(deftest-compiled-only replace-subseq-in-place.no-copy-of-the-source
  (let ((a (make-string 100 :initial-element #\-))
        (b (make-string 200000 :initial-element #\x)))
    (%rsi-copy a b 5)
    (< (min-allocated-bytes-logged (lambda () (dotimes (i 20) (%rsi-copy a b 5)))) 4000))
  t)
