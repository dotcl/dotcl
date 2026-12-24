;;; Once the program has defined a PRINT-OBJECT method on a built-in class, every object the printer writes is
;;; first asked whether such a method applies to it. Asking about an object no method applies to must not
;;; allocate: it did (a boxed enumerator over the method list for every printed object), so the allocation
;;; tests for the printer failed or passed depending on whether a file that defines such a method had run
;;; earlier in the same process.


(defmethod print-object ((x hash-table) stream) (write-string "#<a hash table>" stream))

(defvar *poba-stream* (make-string-output-stream))
(defvar *poba-sink* nil)

(defun poba-write-fixnum () (write 12345 :stream *poba-stream*) (get-output-stream-string *poba-stream*))
(defun poba-write-base-16 () (write 48879 :stream *poba-stream* :base 16) (get-output-stream-string *poba-stream*))
(defun poba-write-to-string () (write-to-string 12345 :base 16))
(defun poba-prin1-to-string-symbol () (prin1-to-string 'poba-symbol))

(defun poba-per-call (fn)
  (funcall fn)
  (let ((best nil))
    (dotimes (run 5)
      (let ((b0 (dotnet:static "System.GC" "GetAllocatedBytesForCurrentThread")))
        (dotimes (i 1000) (setq *poba-sink* (funcall fn)))
        (let ((d (- (dotnet:static "System.GC" "GetAllocatedBytesForCurrentThread") b0)))
          (when (or (null best) (< d best)) (setq best d)))))
    (/ best 1000.0)))

(defun poba-floor (n)
  (let ((best nil))
    (dotimes (run 5)
      (let ((b0 (dotnet:static "System.GC" "GetAllocatedBytesForCurrentThread")))
        (dotimes (i 1000) (setq *poba-sink* (make-string n)))
        (let ((d (- (dotnet:static "System.GC" "GetAllocatedBytesForCurrentThread") b0)))
          (when (or (null best) (< d best)) (setq best d)))))
    (/ best 1000.0)))

(deftest-compiled-only print-object-builtin-override-allocation.write-allocates-only-its-result
  (let ((*print-pretty* nil)
        (rows (list (list #'poba-write-fixnum 5) (list #'poba-write-base-16 4)
                    (list #'poba-write-to-string 4) (list #'poba-prin1-to-string-symbol 12))))
    ;; the method on HASH-TABLE is defined above: the flag the printer keeps is set for good
    (mapcar (lambda (row) (<= (poba-per-call (first row)) (poba-floor (second row)))) rows))
  (t t t t))

(deftest print-object-builtin-override-allocation.the-method-still-applies
  (let ((*print-pretty* nil))
    (list (prin1-to-string (make-hash-table))
          (with-output-to-string (s) (write (make-hash-table) :stream s))
          (write-to-string 12345 :base 16)
          (prin1-to-string '(1 "two" three))))
  ("#<a hash table>" "#<a hash table>" "3039" "(1 \"two\" THREE)"))
