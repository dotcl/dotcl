;;; FORMAT rejects modifiers CLHS 22.3 does not define for a directive (and too many parameters, a
;;; multi-clause ~@[, ~@>). SBCL 2.6.8 signals FORMAT-ERROR for these control strings; dotcl ignored
;;; the modifier. Negative widths are NOT rejected: the spec gives prefix parameters no range.

(defun %fsd-bad (control &rest args)
  (handler-case (progn (apply #'format nil control args) :no-error)
    (error (e) (if (search "FORMAT-ERROR" (prin1-to-string (type-of e)))
                   :format-error (list :other (type-of e))))))

(defun %fsd-shape (control &rest args)
  (handler-case (progn (apply #'format nil control args) :no-error)
    (error (e) (list (if (search "FORMAT-ERROR" (prin1-to-string (type-of e)))
                        :format-error :other)
                    (typep e 'error)
                    (and (search "~" (princ-to-string e)) t)))))

(deftest format-strict-directives.modifier-combinations
  (list (%fsd-bad "~:F" 1.5) (%fsd-bad "~:@F" 1.5) (%fsd-bad "~:E" 1.5)
        (%fsd-bad "~:@E" 1.5) (%fsd-bad "~:G" 1.5) (%fsd-bad "~:@G" 1.5)
        (%fsd-bad "~@I") (%fsd-bad "~:@I") (%fsd-bad "~:@*" 1 2)
        (%fsd-bad "~:?" "~A" '(1)) (%fsd-bad "~:@?" "~A" '(1))
        (%fsd-bad "~:%") (%fsd-bad "~@%") (%fsd-bad "~:@%")
        (%fsd-bad "~:&") (%fsd-bad "~@&") (%fsd-bad "~:@&")
        (%fsd-bad "~:|") (%fsd-bad "~@|") (%fsd-bad "~:@|")
        (%fsd-bad "~:~") (%fsd-bad "~@~") (%fsd-bad "~:@~")
        (%fsd-bad "~:@[a~]" 1) (%fsd-bad "~@[a~;b~]" 1)
        (%fsd-bad "~<~A~@>" "x")
        (%fsd-bad (concatenate 'string "~:@" (string #\newline))))
  (:format-error :format-error :format-error :format-error :format-error
   :format-error :format-error :format-error :format-error :format-error
   :format-error :format-error :format-error :format-error :format-error
   :format-error :format-error :format-error :format-error :format-error
   :format-error :format-error :format-error :format-error :format-error
   :format-error :format-error))

;;; The spec gives prefix parameters no range ("signed decimal numbers") and does not call a
;;; negative mincol or colinc an error, so they are still accepted and treated as 0.
(deftest format-strict-directives.negative-parameters-are-accepted
  (list (format nil "~-5A|" "x") (format nil "~5,-1A|" "x") (format nil "~-5D|" 123)
        (format nil "~vA|" -5 "x") (format nil "~5,0A|" "x"))
  ("x|" "x    |" "123|" "x|" "x    |"))

(deftest format-strict-directives.error-shape
  (list (%fsd-shape "~:F" 1.5) (%fsd-shape "~@I") (%fsd-shape "~@[a~;b~]" 1))
  ((:format-error t t) (:format-error t t) (:format-error t t)))

(deftest format-strict-directives.valid-neighbours
  (list (format nil "~8,2@F" 1.5) (format nil "~8,2F" 1.5)
        (format nil "~:D" 1234567) (format nil "~@D" 123) (format nil "~:@D" 123)
        (format nil "~5A" "x") (format nil "~vA" 5 "x") (format nil "~0A" "x")
        (format nil "~,,,'xA" "x") (format nil "~R" 1234) (format nil "~:R" 1234)
        (format nil "~@R" 1234) (format nil "~:@R" 1234) (format nil "~5T")
        (format nil "~@T") (format nil "~a~:*~a" "x") (format nil "~a~@*~a" "x")
        (format nil "~:I") (format nil "~@_") (format nil "~:@_")
        (format nil "~:C" #\a) (format nil "~@C" #\a) (format nil "~:@C" #\a)
        (format nil "~:{~A~^,~}" '((1) (2))) (format nil "~:@{~A~^,~}" '(1) '(2)))
  ("   +1.50" "    1.50" "1,234,567" "+123" "+123" "x    " "x    " "x" "x"
   "one thousand two hundred thirty-four" "one thousand two hundred thirty-fourth"
   "MCCXXXIV" "MCCXXXIIII" "     " " " "xx" "xx" "" "" "" "a" "#\\a" "a"
   "12" "12"))
