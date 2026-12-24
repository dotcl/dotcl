;;; The control argument of ~{~}, ~:{~}, ~@{~} and ~:@{~} (the directive with an empty body) is a
;;; format control, a string or a function: anything else is a type-error.

(defun %fic-type-error-datum (thunk)
  (handler-case (progn (funcall thunk) :no-error)
    (type-error (e) (type-error-datum e))))

(deftest format-iteration-control.not-a-control
  (list (%fic-type-error-datum (lambda () (format nil "~{~}" 1 2)))
        (%fic-type-error-datum (lambda () (format nil "~{~}" nil '(1))))
        (%fic-type-error-datum (lambda () (format nil "~:{~}" 5 '((1 2)))))
        (%fic-type-error-datum (lambda () (format nil "~@{~}" 'sym 1 2)))
        (%fic-type-error-datum (lambda () (format nil "~:@{~}" 7 '(1 2)))))
  (1 nil 5 sym 7))

(deftest format-iteration-control.valid-neighbours
  (list (format nil "~{~}" "~a" '(1 2))
        (format nil "~{~}" "~a" nil)
        (format nil "~:{~}" "~a~a" '((1 2) (3 4)))
        (format nil "~@{~}" "~a" 1 2)
        (format nil "~:@{~}" "(~a ~a)" '(1 2) '(3 4))
        (format nil "~{~}" (formatter "~a") '(1 2))
        (format nil "~{~a~}" '(1 2))
        (format nil "~2{~a~}" '(1 2 3)))
  ("12" "" "1234" "12" "(1 2)(3 4)" "12" "12" "12"))
