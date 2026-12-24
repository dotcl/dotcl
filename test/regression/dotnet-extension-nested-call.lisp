;;; An extension method call whose callback makes another extension method call:
;;; the outer call keeps reaching its own method when it is made again.

(require "dotcl-thread")

(defun %dxn-list (&rest items)
  (let ((list (dotnet:new "System.Collections.Generic.List`1[System.Int32]")))
    (dolist (i items list) (dotnet:invoke list "Add" i))))

(deftest dotnet-extension-nested-call
  (let* ((list (%dxn-list 1 2 3))
         (f (lambda (x) (+ x (dotnet:invoke list "Max")))))
    (loop repeat 3 collect (dotnet:invoke list "Sum" f)))
  (15 15 15))

(deftest dotnet-extension-nested-call-no-arguments
  (let* ((list (%dxn-list 1 2))
         ;; the selector runs while Sum enumerates, not while Select is called
         (mapped (dotnet:invoke list "Select" (lambda (x) (* x (dotnet:invoke list "Max"))))))
    (loop repeat 3 collect (dotnet:invoke mapped "Sum")))
  (6 6 6))

(deftest dotnet-extension-nested-call-after-error
  (let* ((list (%dxn-list 1 2 3))
         (fail t)
         (f (lambda (x)
              (if fail
                  (progn (dotnet:invoke list "Max") (throw 'dxn :out))
                  x))))
    (list (catch 'dxn (dotnet:invoke list "Sum" f))
          (progn (setq fail nil) (dotnet:invoke list "Sum" f))
          (dotnet:invoke list "Sum" f)))
  (:out 6 6))

(deftest dotnet-extension-nested-call-recursive
  (let ((list (%dxn-list 1 2))
        (depth 0))
    (labels ((f (x)
               (if (< depth 2)
                   (progn (incf depth)
                          (prog1 (+ x (dotnet:invoke list "Sum" #'f))
                            (decf depth)))
                   (+ x (dotnet:invoke list "Min")))))
      (let ((first (dotnet:invoke list "Sum" #'f)))
        (list (= first (dotnet:invoke list "Sum" #'f))
              (= first (dotnet:invoke list "Sum" #'f))))))
  (t t))

(deftest dotnet-extension-nested-call-threads
  (let* ((results (make-array 4 :initial-element nil))
         (shared (%dxn-list 1 2 3))
         (with-max (lambda (x) (+ x (dotnet:invoke shared "Max"))))
         (with-min (lambda (x) (+ x (dotnet:invoke shared "Min"))))
         (threads
           (loop for i below 4
                 collect (let ((i i))
                           (dotcl-thread:make-thread
                            (lambda ()
                              (setf (aref results i)
                                    (remove-duplicates
                                     (loop repeat 200
                                           collect (dotnet:invoke shared "Sum"
                                                                  (if (evenp i) with-max with-min)))))))))))
    (mapc #'dotcl-thread:thread-join threads)
    (coerce results 'list))
  ((15) (9) (15) (9)))
