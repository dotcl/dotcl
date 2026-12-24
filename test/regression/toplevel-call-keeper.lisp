;;; A form run at top level has no frame under it, and a call of a function that owns a compilation unit used to push a keeper
;;; frame of its own for every call (25 ns, per element of a MAPCAR over a list from a script). A top level form is now run
;;; under one keeper frame, so its calls find a frame and push none.

(defun %tck-frames () (dotnet:static "DotCL.LispFunction" "KeeperFrames"))
(defvar *tck-f* (lambda (x) (+ x 1)))
(defvar *tck-list* (loop for i below 2000 collect i))
(defvar *tck-delta*
  (let ((k0 (%tck-frames)))
    (dotimes (i 1000) (funcall *tck-f* i))
    (mapcar *tck-f* *tck-list*)
    (remove-if (lambda (x) (oddp x)) *tck-list*)
    (- (%tck-frames) k0)))

(deftest toplevel-call-keeper.no-frame-per-call
  (< *tck-delta* 10)
  t)

(deftest toplevel-call-keeper.values
  (list (funcall *tck-f* 1) (mapcar *tck-f* '(1 2 3)) (length (remove-if (lambda (x) (oddp x)) *tck-list*))
        (reduce #'+ (mapcar *tck-f* '(1 2 3))))
  (2 (2 3 4) 1000 9))
