;;; A numeric comparison reads its first argument before the second is evaluated,
;;; also when the variable is a declared fixnum and the second argument assigns it
;;; through a macro or a symbol macro.

(defun %coav-macrolet ()
  (let ((pos 0))
    (declare (type fixnum pos))
    (macrolet ((m () '(incf pos 10)))
      (list (= pos (abs (m))) pos))))

(defun %coav-symbol-macro ()
  (let ((pos 0))
    (declare (type fixnum pos))
    (symbol-macrolet ((s (incf pos 10)))
      (list (< pos (abs s)) pos))))

(defmacro %coav-bump (var) `(incf ,var 10))
(defmacro %coav-bump-pos () '(incf pos 10))

(defun %coav-global-macro ()
  (let ((pos 0))
    (declare (type fixnum pos))
    (list (> (the fixnum pos) (abs (%coav-bump-pos))) pos)))

(defun %coav-flet ()
  (let ((pos 0))
    (declare (type fixnum pos))
    (flet ((m () (incf pos 10)))
      (list (>= pos (abs (m))) pos))))

(defun %coav-argument-macro (n)
  (let ((pos 0))
    (declare (type fixnum pos))
    (list (= pos (abs (%coav-bump pos))) (< n pos) pos)))

(deftest comparison-operand-assigns-variable
  (list (%coav-macrolet) (%coav-symbol-macro) (%coav-global-macro) (%coav-flet)
        (%coav-argument-macro 3))
  ((nil 10) (t 10) (nil 10) (nil 10) (nil t 10)))
