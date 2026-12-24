;;; PPRINT-NEWLINE, ~_ and ~I act on a pretty printing stream: a two-way stream that wraps the stream
;;; of a logical block is not one, so a conditional newline written to it does nothing.

(defun %pnws-two (o) (make-two-way-stream (make-string-input-stream "") o))

(deftest pprint-newline-wrapper.directive
  (list (with-output-to-string (o)
          (let ((s (%pnws-two o)))
            (pprint-logical-block (s nil :per-line-prefix ";; ")
              (let ((w (%pnws-two s))) (format w "A ~_B~%C")))))
        (with-output-to-string (o)
          (let ((s (%pnws-two o)))
            (pprint-logical-block (s nil :per-line-prefix ";; ")
              (let ((w (%pnws-two s))) (format w "A ~_B")))))
        (with-output-to-string (o)
          (let ((s (%pnws-two o)))
            (pprint-logical-block (s nil :per-line-prefix ";; ")
              (let ((w (%pnws-two s)))
                (write-string "A " w) (pprint-newline :linear w) (write-string "B" w))))))
  (";; A B
;; C" ";; A B" ";; A B"))

(deftest pprint-newline-wrapper.block-stream-still-breaks
  (list (with-output-to-string (o)
          (let ((s (%pnws-two o)))
            (pprint-logical-block (s nil :per-line-prefix ";; ") (format s "A ~_B~%C"))))
        (with-output-to-string (o)
          (pprint-logical-block (o nil :per-line-prefix ";; ") (format o "A ~_B~%C")))
        (with-output-to-string (o)
          (pprint-logical-block (o nil :prefix "(" :suffix ")") (format o "A ~_B ~:_C ~@_D")))
        (with-output-to-string (o)
          (let ((w (%pnws-two o))) (format w "A ~_B~%C"))))
  (";; A
;; B
;; C" ";; A
;; B
;; C" "(A B C D)" "A B
C"))

(deftest pprint-newline-wrapper.debugger-like
  (with-output-to-string (o)
    (let* ((stream (%pnws-two o)) (out stream))
      (block run
        (pprint-logical-block (out nil :per-line-prefix ";; ")
          (let ((s (make-two-way-stream stream out)))
            (format s "Debugger level ~D entered on ~_~S:~%" 0 'foo)
            (format s "ok"))
          (fresh-line out)
          (return-from run nil)))))
  ";; Debugger level 0 entered on FOO:
;; ok
")
