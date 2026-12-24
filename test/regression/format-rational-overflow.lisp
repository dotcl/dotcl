;;; Rationals too large for a single float overflow in ~F, ~E, ~G and ~$.

(deftest format-rational-overflow.directives
  (labels ((ov (thunk)
             (handler-case (progn (funcall thunk) :no-error)
               (floating-point-overflow () :overflow)
               (error () :other))))
    (let ((big (expt 10 40))
          (big-ratio (/ (expt 10 40) 3)))
      (list (ov (lambda () (format nil "~F" big)))
            (ov (lambda () (format nil "~10F" big)))
            (ov (lambda () (format nil "~E" big)))
            (ov (lambda () (format nil "~G" big)))
            (ov (lambda () (format nil "~$" big)))
            (ov (lambda () (format nil "~F" big-ratio)))
            (ov (lambda () (format nil "~E" big-ratio)))
            (ov (lambda () (format nil "~G" big-ratio)))
            (ov (lambda () (format nil "~$" big-ratio))))))
  (:overflow :overflow :overflow :overflow :overflow
   :overflow :overflow :overflow :overflow))
