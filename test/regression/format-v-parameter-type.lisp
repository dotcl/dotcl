;;; A V parameter takes an integer, a character or NIL (CLHS 22.3). Anything else (a symbol, a string,
;;; a list) is a type-error, except for ~/function/, which hands its parameters on as they are.

(defun %fvp-fn (stream arg colon at &rest params)
  (declare (ignore colon at))
  (format stream "[~s ~s]" arg params))

(defun %fvp-type-error-datum (thunk)
  (handler-case (progn (funcall thunk) :no-error)
    (type-error (e) (type-error-datum e))))

(deftest format-v-parameter-type.not-an-integer-or-character
  (list (%fvp-type-error-datum (lambda () (format nil "~V,D" 'a 1)))
        (%fvp-type-error-datum (lambda () (format nil "~VA" "s" "x")))
        (%fvp-type-error-datum (lambda () (format nil "~V%" '(1))))
        (%fvp-type-error-datum (lambda () (format nil "~V,'xD" :k 1)))
        (%fvp-type-error-datum (lambda () (format nil "~VR" 'r 10))))
  (a "s" (1) :k r))

(deftest format-v-parameter-type.valid-neighbours
  (list (format nil "~V,D" 3 1)
        (format nil "~V,D" nil 1)
        (format nil "~V,'xD" 4 1)
        (format nil "~V,V,V,D" 4 #\* #\, 1)
        (format nil "~VA" 4 "x")
        (format nil "~V/%fvp-fn/" 'a 1)
        (format nil "~V,V/%fvp-fn/" 'a (list 1) 1))
  ("  1" "1" "xxx1" "***1" "x   " "[1 (A)]" "[1 (A (1))]"))
