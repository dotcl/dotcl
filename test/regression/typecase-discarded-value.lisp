;;; TYPECASE / ETYPECASE whose value is discarded (the last form of a DOLIST or LOOP body, a statement) compiles its
;;; clauses for effect: an (INCF N) that nobody reads is not boxed. Same answers as SBCL, for side effects, kept values,
;;; nested forms, no clauses, otherwise, ETYPECASE errors and RETURN-FROM. The expected text is SBCL's answer.

(defvar *tcd-log* nil)
(defun tcd-note (x) (push x *tcd-log*) x)
(defun tcd-sum (xs)
  (let ((a 0) (b 0) (c nil))
    (dolist (x xs)
      (typecase x
        (fixnum (incf a x) (tcd-note (list :fix x)))
        ((or symbol string) (incf b 1) (setq c x))
        (t (decf b 2))))
    (list a b c)))
(defun tcd-etc-sum (xs)
  (let ((len 0))
    (dolist (s xs) (etypecase s (string (incf len (length s))) (character (incf len 1)) (symbol (incf len (length (symbol-name s))))))
    len))
(defun tcd-etc-error (x) (handler-case (progn (etypecase x (integer (tcd-note :int)) (string (tcd-note :str))) :ok) (type-error (e) (list :type-error (type-error-datum e)))))
(defun tcd-value-kept (x) (typecase x (integer (incf x)) (string (length x)) (t :other)))
(defun tcd-value-nested (x) (list (typecase x (integer :i) (string :s)) (etypecase x (integer 1) (string 2) (symbol 3))))
(defun tcd-no-clause (x) (typecase x) (typecase x (integer 1)) :done)
(defun tcd-otherwise (x) (let ((n 0)) (typecase x (integer (incf n)) (otherwise (incf n 10))) n))
(defun tcd-in-loop (xs) (let ((n 0)) (loop for x in xs do (typecase x (integer (incf n x)) (string (incf n (length x))))) n))
(defun tcd-nested (xs) (let ((n 0)) (dolist (x xs) (typecase x (cons (typecase (car x) (integer (incf n (car x))) (t (incf n 100)))) (integer (incf n)))) n))
(defun tcd-special-var (xs) (let ((*print-base* 10) (n 0)) (dolist (x xs) (etypecase x (integer (incf n)) (string (incf n 2)))) n))
(defun tcd-block-return (xs) (block b (dolist (x xs) (typecase x (string (return-from b x)) (integer (tcd-note x)))) :none))
(defun tcd-suite ()
  (setq *tcd-log* nil)
  (list (tcd-sum '(1 2 a "s" 3.5 4)) (tcd-etc-sum '("ab" #\c foo "")) (tcd-etc-error 5) (tcd-etc-error "s") (tcd-etc-error 1.5)
        (tcd-value-kept 5) (tcd-value-kept "abc") (tcd-value-kept 'x) (tcd-value-nested 3) (tcd-value-nested "s") (tcd-value-nested 'q)
        (tcd-no-clause 1) (tcd-otherwise 1) (tcd-otherwise "s") (tcd-in-loop '(1 "ab" 2.5 3)) (tcd-nested '((5) (a) 7 (9 2)))
        (tcd-special-var '(1 "a" 2)) (tcd-block-return '(1 2 "x" 3)) (tcd-block-return '(1 2)) (reverse *tcd-log*)))

(deftest typecase-discarded-value.same-answers-as-sbcl
  (let ((*print-pretty* nil)) (prin1-to-string (tcd-suite)))
  "((7 0 \"s\") 6 :OK :OK (:TYPE-ERROR 1.5) 6 3 :OTHER (:I 1) (:S 2) (NIL 3) :DONE 1 10 6 115 4 \"x\" :NONE ((:FIX 1) (:FIX 2) (:FIX 4) :INT :STR 1 2 1 2))")
