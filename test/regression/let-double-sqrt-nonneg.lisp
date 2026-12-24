;;; (SQRT d2) of a double-float variable that a LET (or a typed LET*, which is compiled as nested LETs) binds to a
;;; form that cannot be negative is a double: it is computed raw, with no box and no generic multiply / divide
;;; around it. A variable bound to a form that can be negative, or assigned, keeps the general path (the root of
;;; a negative double is a complex).

(setf dotcl:*save-sil* t)

(defun %lds-inv (x y m)
  (declare (double-float x y m))
  (let* ((d2 (+ (* x x) (* y y) 0.01d0))
         (inv (/ m (* d2 (sqrt d2)))))
    (declare (double-float d2 inv))
    inv))

(defun %lds-abs (x)
  (declare (double-float x))
  (let* ((a (abs x)) (r (sqrt a))) (declare (double-float a r)) r))

(defun %lds-neg (x y)
  (declare (double-float x y))
  (let* ((d (- x y)) (r (sqrt d))) (declare (double-float d)) r))

(defun %lds-assigned (x)
  (declare (double-float x))
  (let* ((d2 (* x x)) (r (progn (setq d2 (- d2 100d0)) (sqrt d2)))) (declare (double-float d2)) r))

(defun %lds-let (x)
  (declare (double-float x))
  (let ((d2 (* x x))) (declare (double-float d2)) (let ((r (sqrt d2))) (declare (double-float r)) (+ r 1d0))))

(defun %lds-sil-has (fn text) (and (search text (%flat-text (dotcl:function-sil fn))) t))

(deftest let-double-sqrt-nonneg.values
  (list (%lds-inv 1d0 2d0 3d0)
        (%lds-inv 0d0 0d0 1d0)
        (%lds-inv -0d0 -0d0 2d0)
        (%lds-inv 1d200 0d0 1d0)
        (%lds-inv 1d-200 1d-200 1d0)
        (%lds-abs -9d0) (%lds-abs 0d0) (%lds-abs -0d0)
        (%lds-neg 1d0 5d0) (%lds-neg 5d0 1d0)
        (%lds-assigned 3d0) (%lds-assigned 20d0)
        (%lds-let -3d0))
  (0.26752518060405406d0 1000d0 2000d0 0d0 1000d0
   3d0 0d0 0d0
   #C(0d0 2d0) 2d0
   #C(0d0 9.539392014169456d0) 17.320508075688775d0
   4d0))

(deftest let-double-sqrt-nonneg.special-values
  (let* ((inf (* 1d200 1d200)) (nan (- inf inf)))
    (list (%lds-inv inf 0d0 1d0)
          (let ((r (%lds-inv nan 0d0 1d0))) (/= r r))
          (%lds-abs inf)
          (let ((r (%lds-abs nan))) (/= r r))
          (%lds-inv 0d0 0d0 inf)
          (handler-case (%lds-inv 1 2d0 3d0) (type-error () :type-error))
          (handler-case (%lds-abs "a") (type-error () :type-error))))
  (0d0 t #.(* 1d200 1d200) t #.(* 1d200 1d200) :type-error :type-error))

(deftest-compiled-only let-double-sqrt-nonneg.sil
  (list (%lds-sil-has #'%lds-inv "SqrtDoubleBoxed")
        (%lds-sil-has #'%lds-inv "Math.SqrtDouble")
        (%lds-sil-has #'%lds-abs "SqrtDoubleBoxed")
        (%lds-sil-has #'%lds-let "SqrtDoubleBoxed")
        (%lds-sil-has #'%lds-neg "SqrtDoubleBoxed")
        (%lds-sil-has #'%lds-assigned "SqrtDoubleBoxed"))
  (nil t nil nil t t))

(setf dotcl:*save-sil* nil)
