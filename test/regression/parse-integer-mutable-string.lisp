;;; PARSE-INTEGER copied the whole backing string for :start/:end on mutable strings.

(defparameter *pims-buffer*
  (let ((s (make-string 200000 :initial-element #\Space)))
    (setf (char s 0) #\4 (char s 1) #\2)
    s))

(defun %pims-loop (n)
  (let ((sum 0))
    (loop repeat n do (incf sum (parse-integer *pims-buffer* :start 0 :end 2)))
    sum))

(deftest parse-integer-mutable-string.values
  (let ((s (make-string 64 :initial-element #\Space)))
    (setf (char s 1) #\-
          (char s 2) #\1
          (char s 3) #\2
          (char s 4) #\7
          (char s 5) #\x
          (char s 6) #\f
          (char s 7) #\f
          (char s 8) #\z
          (char s 9) #\1
          (char s 10) #\0
          (char s 11) #\1)
    (dotimes (i 30)
      (setf (char s (+ 20 i)) (char "1234567890123456789012345678901234567890" i)))
    (list (multiple-value-list (parse-integer s :start 1 :end 3))
          (multiple-value-list (parse-integer s :start 1 :end 5 :junk-allowed t))
          (multiple-value-list (parse-integer s :start 6 :end 8 :radix 16))
          (multiple-value-list (parse-integer s :start 9 :end 11 :radix 2 :junk-allowed t))
          (multiple-value-list (parse-integer s :start 8 :end 11 :radix 2 :junk-allowed t))
          (multiple-value-list (parse-integer s :start 20 :end 50))
          (multiple-value-list
           (parse-integer (make-array 4 :element-type 'character :initial-contents "x42y")
                          :start 1 :end 3))))
  ((-1 3) (-127 5) (255 8) (2 11) (nil 8) (123456789012345678901234567890 50) (42 3)))

(deftest-compiled-only parse-integer-mutable-string.no-whole-copy
  (list (%pims-loop 2)
        (< (min-allocated-bytes (lambda () (%pims-loop 10)) 5) 100000))
  (84 t))
