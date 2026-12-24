;;; A place macro (ROTATEF, SHIFTF) on a variable that hides a symbol macro of the same name. An analysis
;;; may expand the form while the symbol macro is still visible, and fail when it stands for no place; that
;;; failure says nothing about the form where the variable is bound. A local function called with a literal
;;; argument is compiled with its parameter as such a symbol macro. The tests call COMPILE,
;;; which a build without the emitter does not have.

(defmacro %efs-value (form)
  "FORM compiled as the body of a function of D and called with 7, or the type name of the error."
  `(handler-case (let ((*error-output* (make-broadcast-stream)))
                   (funcall (compile nil '(lambda (d) (declare (ignorable d)) ,form)) 7))
     (error (e) (symbol-name (type-of e)))))

(deftest-emitting-only expansion-failure-symbol-macro.local-function-literal-argument
  (%efs-value (flet ((f (a) (multiple-value-bind (c a) (floor 38 d) (declare (type fixnum c)) (rotatef c a) c)))
                (list (f 38) (f d))))
  (3 3))

(deftest-emitting-only expansion-failure-symbol-macro.let*
  (%efs-value (symbol-macrolet ((a 38))
                (let* ((a (mod 38 d)) (c (floor 38 d))) (declare (type fixnum c)) (rotatef c a) (list a c))))
  (5 3))

(deftest-emitting-only expansion-failure-symbol-macro.shiftf
  (%efs-value (symbol-macrolet ((a 38))
                (let ((a (mod 38 d)) (c (floor 38 d))) (declare (type fixnum c)) (shiftf a c 1) (list a c))))
  (5 1))

(deftest-emitting-only expansion-failure-symbol-macro.lambda-parameter
  (%efs-value (symbol-macrolet ((a 38)) (funcall (lambda (a) (rotatef d a) (list a d)) 1)))
  (7 1))

(deftest-emitting-only expansion-failure-symbol-macro.flet-parameter
  (%efs-value (symbol-macrolet ((a 38)) (flet ((g (a) (rotatef d a) (list a d))) (g 1))))
  (7 1))

;;; Where the symbol macro is what the name means, the error stays.
(deftest-compiled-only expansion-failure-symbol-macro.not-a-place
  (%efs-value (symbol-macrolet ((a 38)) (rotatef d a) a))
  "COMPILED-PROGRAM-ERROR")

;;; And a hidden symbol macro that is a place keeps its place untouched.
(deftest-emitting-only expansion-failure-symbol-macro.hidden-place
  (%efs-value (let ((box (list 1 2)))
                (symbol-macrolet ((a (car box)))
                  (let* ((a (mod 38 d)) (c (floor 38 d))) (declare (type fixnum c)) (rotatef c a) (list a c box)))))
  (5 3 (1 2)))

;;; The other place macros, and the other forms that bind the name.
(deftest-emitting-only expansion-failure-symbol-macro.inner-flet-parameter
  (%efs-value (flet ((f (a) (flet ((g (c a) (shiftf a c 38) a)) (g 0 5)))) (list (f 5) (f 6))))
  (0 0))

(deftest-emitting-only expansion-failure-symbol-macro.psetf
  (%efs-value (flet ((f (a) (flet ((g (c a) (psetf a c c a) (list a c))) (g 0 5)))) (list (f 5) (f 6))))
  ((0 5) (0 5)))

(deftest-emitting-only expansion-failure-symbol-macro.psetq
  (%efs-value (flet ((f (a) (flet ((g (c a) (psetq a c c a) (list a c))) (g 0 5)))) (list (f 5) (f 6))))
  ((0 5) (0 5)))

(deftest-emitting-only expansion-failure-symbol-macro.setf-values
  (%efs-value (flet ((f (a) (flet ((g (c a) (setf (values a c) (floor 38 d)) (list a c))) (g 0 5))))
                (list (f 5) (f 6))))
  ((5 3) (5 3)))

(deftest-emitting-only expansion-failure-symbol-macro.rotatef-with-an-element
  (%efs-value (flet ((f (a) (let ((v (vector 1 2)) (a d)) (rotatef a (svref v 1)) (list a (svref v 1)))))
                (list (f 5) (f 6))))
  ((2 7) (2 7)))

(deftest-emitting-only expansion-failure-symbol-macro.nested-let
  (%efs-value (flet ((f (a) (let ((b d)) (let ((a b) (c (floor 38 d))) (declare (type fixnum c)) (rotatef c a) (list a c)))))
                (list (f 5) (f 6))))
  ((5 7) (5 7)))

;;; PSETQ as a value form, and beside another place macro.
(deftest-emitting-only expansion-failure-symbol-macro.psetq-value
  (%efs-value (flet ((f (z a) (declare (ignorable z)) (flet ((g (c a) (let ((r (psetq a c c a))) (list r a c)))) (g (+ d 1) a))))
                (list (f 0 d) (f 38 1))))
  ((nil 8 7) (nil 8 1)))

(deftest-emitting-only expansion-failure-symbol-macro.psetq-then-incf
  (%efs-value (flet ((f (a) (let ((c 4)) (let ((a c)) (psetq a c c a) (incf c a) (list a c d))))) (list (f d) (f 5))))
  ((4 8 7) (4 8 7)))
