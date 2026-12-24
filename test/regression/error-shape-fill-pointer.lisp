;;; The TYPE-ERROR for a vector without a fill pointer says what was expected: a vector that
;;; has one (CLHS 9.1.4.2: DATUM and EXPECTED-TYPE describe the failed check).

(defun %esfp-error-type (thunk)
  (handler-case (progn (funcall thunk) :no-error)
    (type-error (e)
      (list (typep (type-error-datum e) 'vector)
            (equal (type-error-expected-type e)
                   '(and vector (satisfies array-has-fill-pointer-p)))))))

(deftest error-shape-fill-pointer.vector-pop-and-push-extend
  (list (%esfp-error-type (lambda () (vector-pop (make-array 3))))
        (%esfp-error-type (lambda () (vector-push-extend 1 (make-array 3))))
        (%esfp-error-type (lambda () (vector-push 1 (make-array 3))))
        (%esfp-error-type (lambda () (fill-pointer (make-array 3)))))
  ((t t) (t t) (t t) (t t)))

;;; Vectors that do have one still work, including the empty-vector error.
(deftest error-shape-fill-pointer.valid-vectors
  (let ((v (make-array 3 :fill-pointer 1 :adjustable t)))
    (list (vector-push-extend 7 v) (vector-pop v) (fill-pointer v)
          (handler-case (progn (vector-pop (make-array 3 :fill-pointer 0)) :no-error)
            (error () :error))))
  (1 7 1 :error))
