;;; A function whose result type changes from call to call: a method that takes a type argument
;;; from the result (Select, GroupBy, ToDictionary) is chosen by what the function returns now.

(defvar *%dcr-n* 0)

(defun %dcr-list (&rest items)
  (let ((list (dotnet:new "System.Collections.Generic.List`1[System.Int32]")))
    (dolist (i items list) (dotnet:invoke list "Add" i))))

(defun %dcr-array (seq) (coerce (dotnet:invoke seq "ToArray") 'list))

(deftest dotnet-closed-extension-result-type-select
  (let ((list (%dcr-list 1 2))
        (f (lambda (x) (if (oddp *%dcr-n*) (format nil "s~D" x) (* x 7)))))
    (loop for n in '(0 1 2 3)
          collect (let ((*%dcr-n* n))
                    (%dcr-array (dotnet:invoke list "Select" f)))))
  ((7 14) ("s1" "s2") (7 14) ("s1" "s2")))

(deftest dotnet-closed-extension-result-type-same-every-time
  (let ((list (%dcr-list 1 2))
        (f (lambda (x) (* x 3))))
    (loop repeat 3 collect (%dcr-array (dotnet:invoke list "Select" f))))
  ((3 6) (3 6) (3 6)))

(deftest dotnet-closed-extension-result-type-group-by
  (let ((list (%dcr-list 1 2 3))
        (f (lambda (x) (if (oddp *%dcr-n*) (format nil "k~D" (mod x 2)) (mod x 2)))))
    (loop for n in '(0 1 2)
          collect (let ((*%dcr-n* n))
                    (let ((groups (dotnet:invoke (dotnet:invoke list "GroupBy" f) "GetEnumerator"))
                          (keys nil))
                      (loop while (dotnet:invoke groups "MoveNext")
                            do (push (dotnet:invoke (dotnet:invoke groups "Current") "Key") keys))
                      (nreverse keys)))))
  ((1 0) ("k1" "k0") (1 0)))

(deftest dotnet-closed-extension-result-type-to-dictionary
  (let ((list (%dcr-list 1 2))
        (f (lambda (x) (if (oddp *%dcr-n*) (format nil "k~D" x) (* x 10)))))
    (loop for (n key) in '((0 20) (1 "k2") (2 20))
          collect (let ((*%dcr-n* n))
                    (dotnet:invoke (dotnet:invoke list "ToDictionary" f) "get_Item" key))))
  (2 2 2))

;; The function makes the same call, on itself, with another result type further in.
(deftest dotnet-closed-extension-result-type-nested
  (let ((list (%dcr-list 1 2))
        (inner nil))
    (labels ((f (x)
               (cond ((zerop *%dcr-n*)
                      (setq inner (let ((*%dcr-n* 1))
                                    (%dcr-array (dotnet:invoke list "Select" #'f))))
                      (* x 7))
                     (t (format nil "s~D" x)))))
      (loop repeat 2
            collect (list (%dcr-array (dotnet:invoke list "Select" #'f)) inner))))
  (((7 14) ("s1" "s2")) ((7 14) ("s1" "s2"))))
