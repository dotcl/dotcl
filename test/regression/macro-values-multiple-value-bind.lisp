;;; A MULTIPLE-VALUE-BIND whose value form is a user macro that expands into a VALUES form binds the values without capturing
;;; them (opticl's PIXEL of an image whose type is declared: 128 B a read before). VARIABLE-INFORMATION reports a declared
;;; type with its DEFTYPE names expanded, as SBCL does, which is how such a macro sees the declared dimensions.

(deftype %mm-rgb () '(simple-array (unsigned-byte 8) (* * 3)))

(defmacro %mm-pixel (image y x &environment env)
  (let* ((decl (nth-value 2 (dotcl-cltl2:variable-information image env)))
         (type (cdr (assoc 'type decl))))
    (if (and (consp type) (eq (car type) 'simple-array) (equal (third type) '(* * 3)))
        `(values (aref ,image ,y ,x 0) (aref ,image ,y ,x 1) (aref ,image ,y ,x 2))
        `(values-list (list (aref ,image ,y ,x 0) (aref ,image ,y ,x 1) (aref ,image ,y ,x 2))))))

(defun %mm-bytes (thunk)
  (funcall thunk)
  (min-allocated-bytes-logged thunk 3))

(defvar *%mm-img* (let ((a (make-array '(4 5 3) :element-type '(unsigned-byte 8))))
                    (dotimes (i 4) (dotimes (j 5) (dotimes (k 3) (setf (aref a i j k) (+ (* i 50) (* j 7) k)))))
                    a))

(defun %mm-sum (n)
  (declare (type fixnum n))
  (let ((img *%mm-img*) (s 0))
    (declare (type %mm-rgb img) (type fixnum s))
    (dotimes (i n)
      (multiple-value-bind (r g b) (%mm-pixel img (mod i 4) (mod i 5))
        (incf s (+ r g b))))
    s))

(deftest-compiled-only macro-values-mvb.no-allocation
  (< (%mm-bytes (lambda () (%mm-sum 100000))) 100000)
  t)

(deftest macro-values-mvb.values
  (%mm-sum 20)
  #.(let ((s 0)) (dotimes (i 20) (let ((y (mod i 4)) (x (mod i 5))) (incf s (+ (* y 150) (* x 21) 3)))) s))

(defun %mm-fewer (img)
  (declare (type %mm-rgb img))
  (multiple-value-bind (r g) (%mm-pixel img 1 1) (list r g)))

(defun %mm-more (img)
  (declare (type %mm-rgb img))
  (multiple-value-bind (r g b extra) (%mm-pixel img 1 1) (list r g b extra)))

(defun %mm-untyped (img)
  (multiple-value-bind (r g b) (%mm-pixel img 1 1) (list r g b)))

(deftest macro-values-mvb.arity
  (list (%mm-fewer *%mm-img*) (%mm-more *%mm-img*) (%mm-untyped *%mm-img*))
  ((57 58) (57 58 59 nil) (57 58 59)))

(deftest macro-values-mvb.order-of-evaluation
  (let ((log nil))
    (macrolet ((m2 (a b) `(values (progn (push ,a log) ,a) (progn (push ,b log) ,b))))
      (multiple-value-bind (x y) (m2 1 2) (list x y (reverse log)))))
  (1 2 (1 2)))

(defun %mm-vi (x)
  (declare (type (simple-array double-float (* *)) x) (ignorable x))
  (macrolet ((ty (v &environment env) `',(cdr (assoc 'type (nth-value 2 (dotcl-cltl2:variable-information v env))))))
    (ty x)))

(deftest-compiled-only variable-information.deftype-expanded
  (list (%mm-vi (make-array '(1 1) :element-type 'double-float))
        (let ((v (make-array '(2 2 3) :element-type '(unsigned-byte 8))))
          (declare (type %mm-rgb v) (ignorable v))
          (macrolet ((ty (n &environment env) `',(cdr (assoc 'type (nth-value 2 (dotcl-cltl2:variable-information n env))))))
            (ty v))))
  ((simple-array double-float (* *)) (simple-array (unsigned-byte 8) (* * 3))))
