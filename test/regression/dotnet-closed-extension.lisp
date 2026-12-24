;;; An extension-method call made with a Lisp function (LINQ Select / Where) was resolved on every call: every
;;; candidate of that name, the type arguments inferred by calling the function once, MakeGenericMethod, the
;;; delegate (7.2 us). The closed method and the delegate are kept for the receiver type and the function
;;; object, and a call with no arguments (ToList, Count) keeps its closed method per receiver type. The counter
;;; says how many calls took them; the values are those of the search.

(defun %dce-hits () (dotcl::%dotnet-closed-extension-hits))

(defvar *dce-double* (lambda (x) (* x 2)))
(defvar *dce-odd* (lambda (x) (oddp x)))

(defun %dce-select-loop (arr n)
  (let ((r nil))
    (dotimes (i n) (setq r (dotnet:invoke arr "Select" *dce-double*)))
    r))

(defun %dce-count-loop (arr n)
  (let ((r nil))
    (dotimes (i n) (setq r (dotnet:-> arr ("Where" *dce-odd*) "Count")))
    r))

(deftest-compiled-only dotnet-closed-extension.select-and-where-hit
  (let ((arr (dotnet:new-array "System.Int32" 1 2 3 4 5)))
    (%dce-select-loop arr 3) (%dce-count-loop arr 3)
    (let* ((b0 (%dce-hits))
           (sel (%dce-select-loop arr 300))
           (b1 (%dce-hits))
           (cnt (%dce-count-loop arr 300))
           (b2 (%dce-hits)))
      (list (coerce (dotnet:invoke sel "ToArray") 'list) cnt
            (<= 295 (- b1 b0) 300)
            (<= 590 (- b2 b1) 600))))
  ((2 4 6 8 10) 3 t t))

(deftest-compiled-only dotnet-closed-extension.receiver-types-and-functions-stay-apart
  (let ((arr (dotnet:new-array "System.Int32" 1 2 3))
        (lst (dotnet:new (dotnet:make-generic-type "System.Collections.Generic.List" (list "System.Int32"))))
        (other (lambda (x) (format nil "<~D>" x))))
    (dolist (x '(7 8 9)) (dotnet:invoke lst "Add" x))
    (dotimes (i 3)
      (dotnet:invoke arr "Select" *dce-double*) (dotnet:invoke lst "Select" *dce-double*) (dotnet:invoke arr "Select" other))
    (list (coerce (dotnet:-> arr ("Select" *dce-double*) "ToArray") 'list)
          (coerce (dotnet:-> lst ("Select" *dce-double*) "ToArray") 'list)
          (coerce (dotnet:-> arr ("Select" other) "ToArray") 'list)
          (dotnet:invoke arr "Count")))
  ((2 4 6) (14 16 18) ("<1>" "<2>" "<3>") 3))
