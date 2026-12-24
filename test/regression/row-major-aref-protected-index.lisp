;;; ROW-MAJOR-AREF on a declared double-float array of rank 2 or more is a raw read; a subscript that opens or leaves a
;;; protected region (BLOCK / RETURN, UNWIND-PROTECT, RESTART-BIND, HANDLER-CASE) needs an empty evaluation stack, and the array
;;; was still on it: the method was rejected by the CLR as an invalid program (found by the nightly random differential test).
;;; The array now waits in a local. Same values as the unprotected subscript.

(defmacro %rm-with ((y v) &body body)
  `(let ((,y (make-array '(2 3 1) :element-type 'double-float :initial-element 2.5d0)))
     (setf (aref ,y 1 1 0) ,v)
     ,@body))

(defun %rm-block (v) (%rm-with (y v) (+ 1 (row-major-aref y (block nil (return 4))))))
(defun %rm-uwp (v) (%rm-with (y v) (+ 1d0 (row-major-aref y (unwind-protect 1 nil)))))
(defun %rm-bind (v) (%rm-with (y v) (floor (row-major-aref y (restart-bind () 1)))))
(defun %rm-hc (v) (%rm-with (y v) (* 2 (row-major-aref y (handler-case 4 (error () 0))))))
(defun %rm-stmt (v) (%rm-with (y v) (floor (row-major-aref y (restart-bind () 1))) 7))
(defun %rm-bad-index (v) (%rm-with (y v) (+ 1 (row-major-aref y (restart-bind () nil)))))
(defun %rm-range (v) (%rm-with (y v) (+ 1 (row-major-aref y (block nil (return 6))))))

(deftest row-major-aref-protected-index.values
  (list (%rm-block 9d0) (%rm-uwp 9d0) (multiple-value-list (%rm-bind 9d0)) (%rm-hc 9d0) (%rm-stmt 9d0)
        (%rm-block 0.5d0))
  (10.0d0 3.5d0 (2 0.5d0) 18.0d0 7 1.5d0))

(deftest row-major-aref-protected-index.errors
  (list (handler-case (%rm-bad-index 1d0) (type-error () :type-error) (error () :error))
        (handler-case (%rm-range 1d0) (error () :error)))
  (:type-error :error))
