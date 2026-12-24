;;; (DECLARE (DECLARATION name)) is not a declaration a DECLARE can hold: CLHS 3.3.3 has DECLARATION only
;;; in a proclamation. COMPILE reports it, like any other declaration identifier nothing defines
;;; (SBCL: "unrecognized declaration"), so FAILURE-P is true. It was passed over silently.

(defun %ddw-compile (form)
  (let ((*error-output* (make-broadcast-stream)))
    (multiple-value-list (compile nil form))))

(deftest-emitting-only declare-declaration-warns.failure-p
  (let ((r (%ddw-compile '(lambda () (declare (declaration ddw-name-one))))))
    (list (functionp (first r)) (second r) (third r)))
  (t t t))

(deftest-emitting-only declare-declaration-warns.proclaimed-declaration-is-still-fine
  (progn
    (proclaim '(declaration ddw-proclaimed))
    (let ((r (%ddw-compile '(lambda () (declare (ddw-proclaimed)) 1))))
      (list (functionp (first r)) (third r))))
  (t nil))

(deftest-emitting-only declare-declaration-warns.standard-declarations-are-quiet
  (let ((r (%ddw-compile '(lambda (x) (declare (ignorable x) (optimize speed) (ftype function foo)) 1))))
    (list (functionp (first r)) (third r)))
  (t nil))
