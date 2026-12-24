;;; APPLY with any number of spread arguments (the path past four arguments builds an argument array, filled
;;; through a span) answers as SBCL does: builtins, lambdas with &optional / &rest / &key, an exact arity of 5 to 9,
;;; and the errors of an improper list, too many and too few arguments. The expected text is SBCL's answer.

(defun apc-run ()
  (let ((r '()))
    (flet ((add (x) (push x r)))
      (dotimes (n 13)
        (let ((args (loop for i below n collect (* i 3))))
          (add (list n (apply #'+ args) (apply #'list args) (if args (apply #'max args) :none)
                     (apply (lambda (&rest xs) (list (length xs) (reduce #'+ xs))) args)
                     (apply (lambda (&optional (a 0) (b 1) &rest xs) (list a b (length xs))) args)
                     (apply (lambda (&key (a 1) (b 2) &allow-other-keys) (list a b)) (if (evenp n) (loop for i below n collect (if (evenp i) :c 9)) nil))
                     (apply #'concatenate 'string (mapcar #'princ-to-string args))
                     (apply #'vector args)
                     (apply #'append (mapcar #'list args))))))
      (dolist (n '(5 6 7 8 9))
        (let ((args (loop for i below n collect i)))
          (add (list :exact n
                     (apply (case n (5 (lambda (a b c d e) (list a b c d e))) (6 (lambda (a b c d e f) (list a b c d e f)))
                              (7 (lambda (a b c d e f g) (list a b c d e f g))) (8 (lambda (a b c d e f g h) (list a b c d e f g h)))
                              (t (lambda (a b c d e f g h i) (list a b c d e f g h i))))
                            args)
                     (apply (case n (5 (lambda (a b c d e) (list a b c d e))) (6 (lambda (a b c d e f) (list a b c d e f)))
                              (7 (lambda (a b c d e f g) (list a b c d e f g))) (8 (lambda (a b c d e f g h) (list a b c d e f g h)))
                              (t (lambda (a b c d e f g h i) (list a b c d e f g h i))))
                            (car args) (cdr args))))))
      (add (list :errors
                 (handler-case (apply #'+ 1 2 3 4 5 '(6 7 . 8)) (error () :improper))
                 (handler-case (apply (lambda (a b c d e) (list a b c d e)) '(1 2 3 4 5 6)) (error () :too-many))
                 (handler-case (apply (lambda (a b c d e) (list a b c d e)) '(1 2 3 4)) (error () :too-few))
                 (handler-case (apply #'+ 1 2 3 4 5 6 nil) (error () :bad)))))
    (nreverse r)))

(deftest apply-many-args.same-answers-as-sbcl
  (let ((*print-pretty* nil)) (prin1-to-string (apc-run)))
  "((0 0 NIL :NONE (0 0) (0 1 0) (1 2) \"\" #() NIL) (1 0 (0) 0 (1 0) (0 1 0) (1 2) \"0\" #(0) (0)) (2 3 (0 3) 3 (2 3) (0 3 0) (1 2) \"03\" #(0 3) (0 3)) (3 9 (0 3 6) 6 (3 9) (0 3 1) (1 2) \"036\" #(0 3 6) (0 3 6)) (4 18 (0 3 6 9) 9 (4 18) (0 3 2) (1 2) \"0369\" #(0 3 6 9) (0 3 6 9)) (5 30 (0 3 6 9 12) 12 (5 30) (0 3 3) (1 2) \"036912\" #(0 3 6 9 12) (0 3 6 9 12)) (6 45 (0 3 6 9 12 15) 15 (6 45) (0 3 4) (1 2) \"03691215\" #(0 3 6 9 12 15) (0 3 6 9 12 15)) (7 63 (0 3 6 9 12 15 18) 18 (7 63) (0 3 5) (1 2) \"0369121518\" #(0 3 6 9 12 15 18) (0 3 6 9 12 15 18)) (8 84 (0 3 6 9 12 15 18 21) 21 (8 84) (0 3 6) (1 2) \"036912151821\" #(0 3 6 9 12 15 18 21) (0 3 6 9 12 15 18 21)) (9 108 (0 3 6 9 12 15 18 21 24) 24 (9 108) (0 3 7) (1 2) \"03691215182124\" #(0 3 6 9 12 15 18 21 24) (0 3 6 9 12 15 18 21 24)) (10 135 (0 3 6 9 12 15 18 21 24 27) 27 (10 135) (0 3 8) (1 2) \"0369121518212427\" #(0 3 6 9 12 15 18 21 24 27) (0 3 6 9 12 15 18 21 24 27)) (11 165 (0 3 6 9 12 15 18 21 24 27 30) 30 (11 165) (0 3 9) (1 2) \"036912151821242730\" #(0 3 6 9 12 15 18 21 24 27 30) (0 3 6 9 12 15 18 21 24 27 30)) (12 198 (0 3 6 9 12 15 18 21 24 27 30 33) 33 (12 198) (0 3 10) (1 2) \"03691215182124273033\" #(0 3 6 9 12 15 18 21 24 27 30 33) (0 3 6 9 12 15 18 21 24 27 30 33)) (:EXACT 5 (0 1 2 3 4) (0 1 2 3 4)) (:EXACT 6 (0 1 2 3 4 5) (0 1 2 3 4 5)) (:EXACT 7 (0 1 2 3 4 5 6) (0 1 2 3 4 5 6)) (:EXACT 8 (0 1 2 3 4 5 6 7) (0 1 2 3 4 5 6 7)) (:EXACT 9 (0 1 2 3 4 5 6 7 8) (0 1 2 3 4 5 6 7 8)) (:ERRORS :IMPROPER :TOO-MANY :TOO-FEW 21))")
