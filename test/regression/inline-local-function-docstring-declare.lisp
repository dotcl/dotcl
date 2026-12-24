;;; A local function declared INLINE whose body starts with a docstring and then a
;;; (DECLARE (TYPE ...)) used to fail to compile ("LET: misplaced declaration"): the entry
;;; checks of the declared parameter types were put in front of the docstring and the
;;; declaration. rs-json's output buffer helpers are written this way.

(defun ildd-flet (c)
  (flet ((outc (char)
           "Append a character."
           (declare (type character char))
           (list char)))
    (declare (inline outc))
    (outc c)))

(defun ildd-labels (c)
  (labels ((outc (char)
             "Append a character."
             (declare (type character char))
             (list char)))
    (declare (inline outc))
    (outc c)))

(defun ildd-two-declares (n)
  (flet ((f (x y)
           (declare (type fixnum x))
           "doc between the declarations"
           (declare (type fixnum y))
           (+ x y)))
    (declare (inline f))
    (f n 1)))

(deftest inline-local-function-docstring-declare.flet (ildd-flet #\a) (#\a))
(deftest inline-local-function-docstring-declare.labels (ildd-labels #\b) (#\b))
(deftest inline-local-function-docstring-declare.two-declares (ildd-two-declares 4) 5)
(deftest inline-local-function-docstring-declare.type-still-checked
  (handler-case (progn (ildd-flet 5) :no-error) (error () :error))
  :error)
