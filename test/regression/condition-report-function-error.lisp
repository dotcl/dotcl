;;; A condition whose format control is a function reports by calling it on the stream; an error
;;; the function signals is the error of the printing call, as it is for (FORMAT NIL FN ...).

(defun %crfe-cond (fn &optional args)
  (make-condition 'simple-condition :format-control fn :format-arguments args))

(deftest condition-report-function-error.propagates
  (list (handler-case (format nil "~A" (%crfe-cond (lambda (s &rest a) (declare (ignore s a)) (error "boom"))))
          (error () :error))
        (handler-case (princ-to-string (%crfe-cond (lambda (s &rest a) (declare (ignore s a)) (error "boom"))))
          (error () :error))
        (handler-case (with-output-to-string (o)
                        (format o "level ~_~S:~%" 'foo)
                        (handler-case (format o "~A" (%crfe-cond (lambda (s &rest a) (declare (ignore s a)) (error "boom"))))
                          (error () (format o "#<err>"))))
          (error () :outer-error)))
  (:error :error "level FOO:
#<err>"))

(deftest condition-report-function-error.working-function
  (list (format nil "~A" (%crfe-cond (lambda (s &rest a) (format s "hi ~A" a)) '(1 2)))
        (princ-to-string (make-condition 'simple-error :format-control (lambda (s &rest a) (format s "E~A" a))
                                                       :format-arguments '(7)))
        (handler-case (error (lambda (s &rest a) (format s "ERRF~A" a)) 5)
          (condition (c) (princ-to-string c))))
  ("hi (1 2)" "E(7)" "ERRF(5)"))

(deftest condition-report-function-error.string-control-unchanged
  (format nil "~A" (make-condition 'simple-error :format-control "x ~A" :format-arguments '(1)))
  "x 1")
