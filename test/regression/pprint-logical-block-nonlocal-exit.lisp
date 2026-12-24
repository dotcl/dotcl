;;; Leaving a PPRINT-LOGICAL-BLOCK with :PER-LINE-PREFIX by a non-local exit just after a newline
;;; must not leave the prefix of the line it would have started in the text: what is written to the
;;; stream next is not part of the block (portable-condition-system's debugger help).

(deftest pplb-nonlocal-exit.newline-then-return
  (with-output-to-string (s)
    (block nil
      (pprint-logical-block (s nil :per-line-prefix ";; ")
        (write-string "q" s) (terpri s) (return)))
    (write-string "after" s) (terpri s) (write-string "next" s))
  ";; q
after
next")

(deftest pplb-nonlocal-exit.fresh-line-then-return-from
  (with-output-to-string (s)
    (block done
      (pprint-logical-block (s nil :per-line-prefix ";; ")
        (write-string "a" s) (terpri s) (write-string "b" s)
        (return-from done (fresh-line s))))
    (write-string "x" s))
  ";; a
;; b
x")

(deftest pplb-nonlocal-exit.normal-exit-unchanged
  (with-output-to-string (s)
    (pprint-logical-block (s nil :per-line-prefix ";; ")
      (write-string "q" s) (terpri s))
    (write-string "after" s))
  ";; q
;; after")

(deftest pplb-nonlocal-exit.value-of-block
  (block nil
    (list (pprint-logical-block (*standard-output* nil) 7)
          (with-output-to-string (s)
            (pprint-logical-block (s nil :per-line-prefix "> ") (write-string "z" s)))))
  (nil "> z"))

;;; portable-condition-system's shape: the block is on a stream whose output is a two-way stream.
(defun pplb-two-way-command (stream)
  (let ((out stream))
    (fresh-line stream)
    (pprint-logical-block (out nil :per-line-prefix ";; ")
      (return-from pplb-two-way-command
        (prog1 (progn (format out "a~%~%b") 1)
          (fresh-line out))))))

(deftest pplb-nonlocal-exit.two-way-stream
  (with-output-to-string (o)
    (pplb-two-way-command (make-two-way-stream (make-string-input-stream "") o))
    (write-string "after" o))
  ";; a
;; 
;; b
after")
