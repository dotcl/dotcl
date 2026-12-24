;;; Method dispatch on the array classes: the class of an array tells simple from non-simple, a
;;; vector from an array of another rank, and the kind of element, and the dispatch memo keeps
;;; those apart, so what is chosen does not depend on which array was dispatched on first.

(defgeneric dac-q1 (x))
(defmethod dac-q1 ((x simple-vector)) :simple-vector)
(defmethod dac-q1 ((x vector)) :vector)

(defgeneric dac-q2 (x))
(defmethod dac-q2 ((x vector)) :vector)
(defmethod dac-q2 ((x simple-vector)) :simple-vector)

(defgeneric dac-q3 (x))
(defmethod dac-q3 ((x simple-string)) :simple-string)
(defmethod dac-q3 ((x string)) :string)

(defgeneric dac-q4 (x))
(defmethod dac-q4 ((x simple-array)) :simple-array)
(defmethod dac-q4 ((x t)) :t)

(defgeneric dac-q5 (x))
(defmethod dac-q5 ((x simple-bit-vector)) :simple-bit-vector)
(defmethod dac-q5 ((x bit-vector)) :bit-vector)

(defgeneric dac-q6 (x))
(defmethod dac-q6 ((x sequence)) :sequence)

(defgeneric dac-q7 (x))
(defmethod dac-q7 ((x vector)) :vector)

(defgeneric dac-q8 (x))
(defmethod dac-q8 ((x array)) :array)
(defmethod dac-q8 ((x simple-array)) :simple-array)

(defclass dac-c () ())
(defgeneric dac-q9 (x))
(defmethod dac-q9 ((x dac-c)) :instance)
(defmethod dac-q9 ((x t)) :t)

;; the adjustable vector first, then the simple one, and the other way round
(deftest dispatch-array-classes.simple-vector-and-vector
  (list (dac-q1 (vector 1)) (dac-q1 (make-array 2 :adjustable t)) (dac-q1 (vector 2)))
  (:simple-vector :vector :simple-vector))

(deftest dispatch-array-classes.adjustable-first
  (list (dac-q2 (make-array 2 :adjustable t)) (dac-q2 (vector 1)) (dac-q2 (make-array 2 :fill-pointer 1)))
  (:vector :simple-vector :vector))

(deftest dispatch-array-classes.strings
  (list (dac-q3 "a") (dac-q3 (make-string 2))
        (dac-q3 (make-array 2 :element-type 'character :adjustable t))
        (dac-q3 (make-array 2 :element-type 'character :fill-pointer 1)))
  (:simple-string :simple-string :string :string))

(deftest dispatch-array-classes.simple-array
  (list (dac-q4 (vector 1)) (dac-q4 (make-array '(2 2))) (dac-q4 "a")
        (dac-q4 (make-array 2 :adjustable t)) (dac-q4 (make-array '(2 2) :adjustable t)) (dac-q4 5))
  (:simple-array :simple-array :simple-array :t :t :t))

(deftest dispatch-array-classes.bit-vectors
  (list (dac-q5 (make-array 3 :element-type 'bit)) (dac-q5 (make-array 3 :element-type 'bit :adjustable t))
        (dac-q5 (make-array 3 :element-type 'bit :fill-pointer 2)))
  (:simple-bit-vector :bit-vector :bit-vector))

(deftest dispatch-array-classes.sequence-method-reaches-every-vector
  (list (dac-q6 "a") (dac-q6 (vector 1)) (dac-q6 (make-array 2 :adjustable t)) (dac-q6 '(1))
        (dac-q6 (make-array 3 :element-type '(unsigned-byte 8))))
  (:sequence :sequence :sequence :sequence :sequence))

(deftest dispatch-array-classes.single-method
  (list (dac-q7 "a") (dac-q7 (vector 1)) (dac-q7 (make-array 2 :adjustable t))
        (dac-q7 (make-array 3 :element-type '(unsigned-byte 8))) (dac-q7 (make-array 3 :element-type 'bit)))
  (:vector :vector :vector :vector :vector))

(deftest dispatch-array-classes.array-and-simple-array
  (list (dac-q8 (make-array '(2 2))) (dac-q8 (make-array '(2 2) :adjustable t)) (dac-q8 (vector 1))
        (dac-q8 (make-array 2 :adjustable t)))
  (:simple-array :array :simple-array :array))

(deftest dispatch-array-classes.standard-classes-unchanged
  (list (dac-q9 (make-instance 'dac-c)) (dac-q9 "a") (dac-q9 (vector 1)) (dac-q9 (make-instance 'dac-c)))
  (:instance :t :t :instance))

;; Arrays with no possible element (element type NIL): whether the dispatch treats one as a
;; string is whether TYPEP does, and its class is a string class when it is one. (dotcl takes
;; the NIL-element array to be a string, as CLHS 16.1.1 has it; SBCL does not.)
(defgeneric dac-qs (x))
(defmethod dac-qs ((x string)) :string)
(defmethod dac-qs ((x vector)) :vector)
(defmethod dac-qs ((x t)) :t)

(deftest dispatch-array-classes.nil-element-arrays-agree-with-typep
  (loop for x in (list (make-array 3 :element-type nil) (make-array 3 :element-type nil :adjustable t)
                       (make-array 0 :element-type nil) (make-array 3 :element-type 'base-char)
                       (make-array 3 :element-type '(unsigned-byte 8)) (make-array 3 :element-type 'bit))
        collect (list (eq (typep x 'string) (eq (dac-qs x) :string))
                      (eq (typep x 'string) (and (subtypep (class-name (class-of x)) 'string) t))))
  ((t t) (t t) (t t) (t t) (t t) (t t)))
