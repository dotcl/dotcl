;;; READ-FROM-STRING of a plain decimal ("1234.56") reads it as the reader does, without making a
;;; stream and a token buffer per call: a CSV or a text format is parsed with it a number at a time.

(deftest read-from-string-decimal.values
  (list (multiple-value-list (read-from-string "1234.56"))
        (multiple-value-list (read-from-string "-0.25"))
        (multiple-value-list (read-from-string "+.5"))
        (multiple-value-list (read-from-string ".5"))
        (multiple-value-list (read-from-string "007.50")))
  ((1234.56 7) (-0.25 5) (0.5 3) (0.5 2) (7.5 6)))

(deftest read-from-string-decimal.format
  (list (type-of (read-from-string "1.5"))
        (let ((*read-default-float-format* 'double-float)) (type-of (read-from-string "1.5")))
        (let ((*read-default-float-format* 'double-float)) (read-from-string "0.1")))
  (single-float double-float 0.1d0))

(deftest read-from-string-decimal.agrees-with-reader
  ;; a trailing space leaves the fast path: both ways must read the same number
  (let ((*read-default-float-format* 'double-float))
    (loop for s in '("0.1" "123456789.123456789" "1.7976931348623157" "4.9e-324x" "0.000001" "-0.0")
          for a = (ignore-errors (read-from-string s))
          for b = (ignore-errors (read-from-string (concatenate 'string s " ")))
          always (eql a b)))
  t)

(deftest read-from-string-decimal.not-decimal
  (list (multiple-value-list (read-from-string "12."))
        (multiple-value-list (read-from-string "1.5e2"))
        (multiple-value-list (read-from-string "1.5.2"))
        (let ((*read-base* 16)) (multiple-value-list (read-from-string "1.5"))))
  ((12 3) (150.0 5) (|1.5.2| 5) (1.5 3)))

(deftest read-from-string-decimal.read-suppress
  (let ((*read-suppress* t)) (values (read-from-string "1.5")))
  nil)

(defun %rfs-bytes (n)
  (min-allocated-bytes-logged (lambda () (dotimes (i n) (read-from-string "1234.56"))
    )))

(deftest-compiled-only read-from-string-decimal.no-reader-per-call
  (progn (%rfs-bytes 100)
         (< (%rfs-bytes 1000) (* 1000 200)))
  t)
