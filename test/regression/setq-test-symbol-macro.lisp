;;; (IF (SETQ V TEST) ...) where V is a symbol macro is a SETF of its place: the place's subforms
;;; are evaluated before TEST.

(deftest setq-test-symbol-macro.place-subforms-first
  (let ((arr (vector 0 0 0)) (i 0))
    (symbol-macrolet ((v (aref arr i)))
      (if (setq v (progn (incf i) (< i 5))) (list (coerce arr 'list) i) :no)))
  ((t 0 0) 1))

(deftest setq-test-symbol-macro.false-value
  (let ((arr (vector 0 0 0)) (i 0))
    (symbol-macrolet ((v (aref arr i)))
      (if (setq v (progn (incf i) (> i 5))) :yes (list (coerce arr 'list) i))))
  ((nil 0 0) 1))

(deftest setq-test-symbol-macro.plain-variable
  (let ((v 0) (i 0))
    (list (if (setq v (progn (incf i) (< i 5))) :yes :no) v i))
  (:yes t 1))
