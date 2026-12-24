;;; A local function opened at a call with a literal number keeps its parameter
;;; a variable when a symbol macro in the body assigns it.

(define-symbol-macro %ilcs-bump (incf %ilcs-x 1))

(defun %ilcs-global ()
  (flet ((h (%ilcs-x)
           (list (car (list 1 2 3 4 5 6 7 8 9)) (cdr (list 1 2 3 4 5 6 7 8 9))
                 (cdr (list 1 2 3 4 5 6 7 8 9)) %ilcs-bump %ilcs-x)))
    (list (h 1) (h 3))))

(defun %ilcs-local ()
  (flet ((h (x) (symbol-macrolet ((bump (incf x 1)))
                  (list bump x))))
    (list (h 1) (h 3))))

(deftest inline-local-constant-symbol-macro
  (list (mapcar (lambda (r) (last r 2)) (%ilcs-global)) (%ilcs-local))
  (((2 2) (4 4)) ((2 2) (4 4))))
