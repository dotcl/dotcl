;;; PARSE-INTEGER over a string it scans in place: the values and errors of every keyword form, those of SBCL.

(defun %pib (thunk)
  (handler-case (multiple-value-list (funcall thunk))
    (parse-error () :parse-error)
    (type-error () :type-error)))

(defvar *pib-buf* (make-array 13 :element-type 'character :initial-contents "  -123  45  x"))
(defvar *pib-adj* (make-array 8 :element-type 'character :fill-pointer 4 :adjustable t
                                :initial-contents "12345678"))
(defvar *pib-disp* (make-array 4 :element-type 'character
                                 :displaced-to (make-array 8 :element-type 'character :initial-contents "ab9876cd")
                                 :displaced-index-offset 2))

(deftest parse-integer-boundaries.plain
  (mapcar #'%pib
          (list (lambda () (parse-integer "123")) (lambda () (parse-integer "  123  "))
                (lambda () (parse-integer "-123")) (lambda () (parse-integer "+123"))
                (lambda () (parse-integer "")) (lambda () (parse-integer "   "))
                (lambda () (parse-integer "12x")) (lambda () (parse-integer "12x" :junk-allowed t))
                (lambda () (parse-integer "x" :junk-allowed t)) (lambda () (parse-integer "1 2"))
                (lambda () (parse-integer "ff" :radix 16)) (lambda () (parse-integer "FF" :radix 16))
                (lambda () (parse-integer "zz" :radix 36)) (lambda () (parse-integer "12" :radix 2))
                (lambda () (parse-integer "12" :junk-allowed t :radix 3))
                (lambda () (parse-integer "12" :radix 1)) (lambda () (parse-integer "12" :radix 37))))
  ((123 3) (123 7) (-123 4) (123 4) :parse-error :parse-error :parse-error (12 2)
   (nil 0) :parse-error (255 2) (255 2) (1295 2) :parse-error (5 2) :type-error :type-error))

(deftest parse-integer-boundaries.start-end
  (mapcar #'%pib
          (list (lambda () (parse-integer "123456789" :start 2))
                (lambda () (parse-integer "123456789" :end 3))
                (lambda () (parse-integer "123456789" :start 2 :end 5))
                (lambda () (parse-integer "123456789" :start 9))
                (lambda () (parse-integer "123456789" :start 10))
                (lambda () (parse-integer "123456789" :end 10))
                (lambda () (parse-integer "123456789" :start 5 :end 2))
                (lambda () (parse-integer "123456789" :start -1))
                (lambda () (parse-integer "123456789" :start nil))
                (lambda () (parse-integer "123456789" :end nil))
                (lambda () (parse-integer "123456789" :start 'a))))
  ((3456789 9) (123 3) (345 5) :parse-error :type-error :type-error :type-error :type-error
   :type-error (123456789 9) :type-error))

(deftest parse-integer-boundaries.buffers
  (mapcar #'%pib
          (list (lambda () (parse-integer *pib-buf* :start 2 :end 6))
                (lambda () (parse-integer *pib-buf* :start 8 :end 10))
                (lambda () (parse-integer *pib-buf*))
                (lambda () (parse-integer *pib-buf* :junk-allowed t))
                (lambda () (parse-integer *pib-buf* :start 8 :junk-allowed t))
                (lambda () (parse-integer *pib-buf* :start 2 :end 6 :radix 8 :junk-allowed nil))
                ;; a vector with a fill pointer is read to its fill pointer
                (lambda () (parse-integer *pib-adj*))
                (lambda () (parse-integer *pib-adj* :start 1 :end 3))
                (lambda () (parse-integer *pib-adj* :end 5))
                ;; displaced
                (lambda () (parse-integer *pib-disp*))
                (lambda () (parse-integer *pib-disp* :start 1 :end 3))
                (lambda () (parse-integer (coerce "42" 'simple-base-string)))))
  ((-123 6) (45 10) :parse-error (-123 6) (45 10) (-83 6) (1234 4) (23 3) :type-error
   (9876 4) (87 3) (42 2)))

(deftest parse-integer-boundaries.big-and-edges
  (mapcar #'%pib
          (list (lambda () (parse-integer "123456789012345678901234567890"))
                (lambda () (parse-integer "x123456789012345678901234567890y" :start 1 :end 31))
                (lambda () (parse-integer "-99999999999999999999999"))
                (lambda () (parse-integer "9223372036854775807"))
                (lambda () (parse-integer "9223372036854775808"))
                (lambda () (parse-integer "-9223372036854775808"))
                (lambda () (parse-integer 5)) (lambda () (parse-integer nil)) (lambda () (parse-integer #\a))
                (lambda () (parse-integer (string #\Tab) :junk-allowed t))
                (lambda () (parse-integer (format nil "~c42~c" #\Newline #\Return)))
                (lambda () (let ((s (copy-seq "12345"))) (parse-integer s :start 1 :end 4)))
                (lambda () (parse-integer (string-upcase "abc") :radix 16))))
  ((123456789012345678901234567890 30) (123456789012345678901234567890 31)
   (-99999999999999999999999 24) (9223372036854775807 19) (9223372036854775808 19)
   (-9223372036854775808 20) :type-error :type-error :type-error (nil 1) (42 4) (234 4)
   (2748 3)))

;; The string is not modified by the scan, and a later change to it is seen.
(deftest parse-integer-boundaries.reads-the-current-contents
  (let ((s (copy-seq "123456")))
    (list (parse-integer s :start 0 :end 3)
          (progn (setf (char s 1) #\9) (parse-integer s :start 0 :end 3))
          s))
  (123 193 "193456"))
