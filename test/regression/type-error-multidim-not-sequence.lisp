;;; A multi-dimensional array is not a sequence: ELT and REVERSE signal a type-error against
;;; SEQUENCE (they used to treat it as a flat vector).

(defmacro %tem (form)
  `(handler-case ,form
     (type-error (e) (list (equalp (type-error-datum e) (make-array '(2 2) :initial-element 0))
                           (type-error-expected-type e)))
     (error (e) (list :other (type-of e)))))

(deftest type-error-multidim.elt-reverse
  (list (%tem (elt (make-array '(2 2) :initial-element 0) 0))
        (%tem (reverse (make-array '(2 2) :initial-element 0))))
  ((t sequence) (t sequence)))

(deftest type-error-multidim.vectors-still-work
  (and (eql (elt (vector 1 2 3) 1) 2)
       (equalp (reverse (vector 1 2 3)) #(3 2 1))
       (eql (elt "abc" 2) #\c)
       (equalp (reverse (make-array 3 :element-type 'bit :initial-element 1)) #*111))
  t)
