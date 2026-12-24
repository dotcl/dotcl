;;; The ERROR boundary around a Lisp function called as a .NET delegate is built once per
;;; thread and nesting depth, not once per call. What it guards is unchanged: an error inside a
;;; callback is contained at that callback, a callback nested in a callback of the same delegate
;;; has its own boundary, and a call allocates no handler objects.

(defvar *dcb-fn* nil)

(deftest delegate-callback-boundary.error-is-contained-at-each-call
  (let ((d (dotnet:make-delegate "System.Func`2[[System.Int32],[System.Int32]]"
                                 (lambda (x) (if (minusp x) (error "negative") (* x 2))))))
    (list (dotnet:invoke d "Invoke" 3)
          (dotnet:invoke d "Invoke" -1)
          (dotnet:invoke d "Invoke" 4)
          (dotnet:invoke d "Invoke" -2)
          (dotnet:invoke d "Invoke" 5)))
  (6 0 8 0 10))

(deftest delegate-callback-boundary.nested-calls-of-one-delegate
  (let ((d nil))
    (setq d (dotnet:make-delegate "System.Func`2[[System.Int32],[System.Int32]]"
                                  (lambda (x)
                                    (cond ((zerop x) (error "bottom"))
                                          ((= x 3) (+ 100 (dotnet:invoke d "Invoke" (1- x))))
                                          (t (+ 1 (dotnet:invoke d "Invoke" (1- x))))))))
    ;; the error at depth 0 is contained there, as 0; each outer level adds to it
    (list (dotnet:invoke d "Invoke" 2) (dotnet:invoke d "Invoke" 5) (dotnet:invoke d "Invoke" 0)
          (dotnet:invoke d "Invoke" 2)))
  (2 104 0 2))

(deftest delegate-callback-boundary.error-in-a-handler-inside-a-callback
  ;; an error signalled while a handler-bind handler runs inside the callback is seen by the
  ;; outer boundary only, and contained there
  (let ((d (dotnet:make-delegate "System.Func`2[[System.Int32],[System.Int32]]"
                                 (lambda (x)
                                   (handler-bind ((error (lambda (c) (declare (ignore c)) (error "from handler"))))
                                     (error "first"))
                                   x))))
    (list (dotnet:invoke d "Invoke" 7) (dotnet:invoke d "Invoke" 8)))
  (0 0))

(defun %dcb-loop (d)
  (dotimes (i 1000) (dotnet:invoke d "Invoke" 1)))

(deftest-compiled-only delegate-callback-boundary.no-boundary-garbage
  (let ((d (dotnet:make-delegate "System.Func`2[[System.Int32],[System.Int32]]" (lambda (x) x))))
    (%dcb-loop d)
    ;; about 600 bytes a call (a handler function, its closure, a binding and cluster) before
    (< (min-allocated-bytes (lambda () (%dcb-loop d))) 400000))
  t)
