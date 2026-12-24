;;; (apply #'concatenate 'string list) and (funcall #'concatenate ...) with one or two sequences take the same direct
;;; entries as the compiled call: cl-json builds every key with (apply #'concatenate 'string parts). The results are
;;; the ones the general path gives.

(defun %cad-bytes (fn &rest args)
  (apply fn args) (apply fn args)
  (let ((best nil))
    (dotimes (k 10)
      (let ((a (dotnet:static "System.GC" "GetAllocatedBytesForCurrentThread")))
        (dotimes (i 50) (apply fn args))
        (let ((per (/ (- (dotnet:static "System.GC" "GetAllocatedBytesForCurrentThread") a) 50)))
          (when (or (null best) (< per best)) (setf best per)))))
    best))
(defun %cad-apply (type parts) (apply #'concatenate type parts))

(deftest %cad-values
  (list (%cad-apply 'string (list "" "NAME" ""))
        (%cad-apply 'string (list "ab" "cd"))
        (%cad-apply 'string (list "ab"))
        (%cad-apply 'string nil)
        (%cad-apply 'simple-string (list "x" "y" "z"))
        (%cad-apply 'string (list "ab" '(#\c #\d) #(#\e)))
        (%cad-apply 'string (list "ab" "c" "d" "e"))
        (%cad-apply 'list (list '(1 2) #(3) "ab"))
        (%cad-apply 'list (list '(1 2) '(3)))
        (coerce (%cad-apply 'vector (list '(1 2) #(3))) 'list)
        (coerce (%cad-apply '(vector t) (list '(1 2) '(3) '(4))) 'list)
        (%cad-apply 'base-string (list "ab" "cd"))
        (type-of (%cad-apply 'string (list "ab" "cd")))
        (funcall #'concatenate 'string "foo" "bar")
        (funcall #'concatenate 'string "foo" "bar" "baz")
        (handler-case (%cad-apply 'string (list "ab" 5)) (error () :error))
        (handler-case (%cad-apply 'string (list "ab" "cd" 5)) (error () :error))
        (handler-case (%cad-apply 'integer (list "ab" "cd")) (error () :error))
        (handler-case (apply #'concatenate nil) (error () :error)))
  ("NAME" "abcd" "ab" "" "xyz" "abcde" "abcde" (1 2 3 #\a #\b) (1 2 3) (1 2 3) (1 2 3 4) "abcd"
   (simple-array character (4)) "foobar" "foobarbaz" :error :error :error :error))

(deftest-emitting-only %cad-allocation
  (list (< (%cad-bytes #'%cad-apply 'string (list "" "NAME" "")) 150)
        (< (%cad-bytes #'%cad-apply 'string (list "ab" "cd")) 150))
  (t t))
