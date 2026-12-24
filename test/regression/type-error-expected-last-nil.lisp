;;; The last built-ins whose type-error had no expected type: GET-OUTPUT-STREAM-STRING of a
;;; non-stream, MAKE-CONDITION of a compound type it cannot resolve, FDEFINITION of a cons that is
;;; not a function name.

(defmacro %tel (form)
  `(handler-case ,form
     (type-error (e) (list (type-error-datum e) (type-error-expected-type e)))
     (error (e) (list :other (type-of e)))))

(deftest type-error-last-nil.get-output-stream-string
  (list (%tel (get-output-stream-string 5)) (%tel (get-output-stream-string 'a)))
  ((5 stream) (a stream)))

(deftest type-error-last-nil.make-condition-compound
  (%tel (make-condition '(1)))
  ((1) (or cons symbol class)))

(deftest type-error-last-nil.fdefinition-cons
  (let ((r (%tel (fdefinition (list 1)))))
    (list (first r) (typep (list 1) (second r)) (typep 'car (second r)) (typep (list 'setf 'car) (second r))))
  ((1) nil t t))

(deftest type-error-last-nil.still-works
  (let ((s (make-string-output-stream)))
    (write-string "ab" s)
    (list (get-output-stream-string s) (functionp (fdefinition 'car)) (typep (make-condition 'simple-error) 'simple-error)))
  ("ab" t t))
