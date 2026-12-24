;;; (setf (fill-pointer v) x) with an x that is not an integer names x and UNSIGNED-BYTE (it named
;;; the vector and NIL); a vector without a fill pointer is the datum with its own expected type.

(defmacro %tefp (form)
  `(handler-case ,form
     (type-error (e) (list (type-error-datum e) (type-error-expected-type e)))
     (error (e) (list :other (type-of e)))))

(deftest type-error-setf-fill-pointer.not-an-integer
  (let ((v (make-array 3 :fill-pointer 1)))
    (list (%tefp (setf (fill-pointer v) 'a)) (%tefp (setf (fill-pointer v) 1.5))))
  ((a unsigned-byte) (1.5 unsigned-byte)))

(deftest type-error-setf-fill-pointer.no-fill-pointer
  (let ((r (%tefp (setf (fill-pointer (vector 1 2)) 1))))
    (list (equalp (first r) #(1 2)) (second r)))
  (t (and vector (satisfies array-has-fill-pointer-p))))

(deftest type-error-setf-fill-pointer.still-works
  (let ((v (make-array 3 :fill-pointer 1)))
    (setf (fill-pointer v) 2)
    (list (fill-pointer v) (length v)))
  (2 2))
