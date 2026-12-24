;;; The helpers a DOTIMES expansion calls are functions, not only compiler
;;; intrinsics: a code walker that interprets the expansion (arnesi's
;;; WITH-CALL/CC) applies each operator by name, and %DOTIMES-1+ used to be
;;; undefined there.

(deftest dotimes-expansion-runs.helpers-are-fbound
  (mapcar (lambda (n) (fboundp (find-symbol n "DOTCL-INTERNAL")))
          '("%DOTIMES-LIMIT" "%DOTIMES-1+"))
  (t t))

(deftest dotimes-expansion-runs.increment
  (list (funcall (find-symbol "%DOTIMES-1+" "DOTCL-INTERNAL") 4)
        (funcall (find-symbol "%DOTIMES-1+" "DOTCL-INTERNAL") most-positive-fixnum))
  (5 #.(1+ most-positive-fixnum)))

;;; The expansion itself, evaluated as the data it is: every operator it uses
;;; is called through FUNCALL of its symbol, as a walker's interpreter does.
(deftest dotimes-expansion-runs.walker-style-evaluation
  (let ((counter 0) (limit (funcall (find-symbol "%DOTIMES-LIMIT" "DOTCL-INTERNAL") 5)) (i 0))
    (loop (when (>= i limit) (return))
          (incf counter)
          (setq i (funcall (find-symbol "%DOTIMES-1+" "DOTCL-INTERNAL") i)))
    (list counter i))
  (5 5))
