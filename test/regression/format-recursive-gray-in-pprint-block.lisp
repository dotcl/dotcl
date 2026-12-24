;;; FORMAT with ~? (or ~{ ~}) to a Gray stream, inside a PPRINT-LOGICAL-BLOCK of an
;;; unrelated stream, writes all its text to the Gray stream. The text before the
;;; recursive directive used to be flushed to the block's stream instead.
(require "dotcl-gray")


(defclass frgp-out (dotcl-gray:fundamental-character-output-stream)
  ((chars :initform nil :accessor frgp-chars)))
(defmethod dotcl-gray:stream-write-char ((s frgp-out) c) (push c (frgp-chars s)) c)
(defmethod dotcl-gray:stream-line-column ((s frgp-out)) nil)

(defun %frgp-run (fn)
  (let* ((g (make-instance 'frgp-out))
         (seen (make-string-output-stream))
         (outer (with-output-to-string (o)
                  (let ((*print-pretty* t))
                    (pprint-logical-block (o nil)
                      (funcall fn g)
                      (write-string "|" o))))))
    (declare (ignorable seen))
    (list (coerce (reverse (frgp-chars g)) 'string) outer)))

(deftest format-recursive-gray-in-pprint-block.recursive
  (%frgp-run (lambda (g) (format g "~A: ~?" "Host" "~A" (list "x"))))
  ("Host: x" "|"))

(deftest format-recursive-gray-in-pprint-block.iteration
  (%frgp-run (lambda (g) (format g "<~A ~{~A~^,~}>" "L" (list 1 2 3))))
  ("<L 1,2,3>" "|"))

(deftest format-recursive-gray-in-pprint-block.plain-text-still-works
  (%frgp-run (lambda (g) (format g "~A: ~A" "Host" "x")))
  ("Host: x" "|"))

(deftest format-recursive-gray-in-pprint-block.block-text-still-reaches-block
  (let ((g (make-instance 'frgp-out)))
    (list (with-output-to-string (o)
            (let ((*print-pretty* t))
              (pprint-logical-block (o nil :prefix "(" :suffix ")")
                (format o "~A: ~?" "Host" "~A" (list "x")))))
          (frgp-chars g)))
  ("(Host: x)" nil))
