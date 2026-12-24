;;; (simple-array ELEMENT 1), the rank form of a one-dimensional simple array type, is tested like
;;; (simple-array ELEMENT (*)): the element type is upgraded once and the answer kept per stored
;;; element type, not worked out again by the general TYPEP on every test. esrap's chunk cache
;;; slot is declared with such a type, and checking it took 2.7 us a structure.

(deftype tsar-chunk () '(simple-array t 1))
(deftype tsar-chunks () '(simple-array (or (eql 0) tsar-chunk) 1))
(deftype tsar-elt () 'fixnum)

(deftest typep-simple-array-rank-form.answers
  (let ((v (make-array 3 :initial-element 0))
        (fv (make-array 3 :element-type 'fixnum :initial-element 0))
        (s (make-string 3 :initial-element #\a)))
    (list (typep v 'tsar-chunks)
          (typep v '(simple-array t 1))
          (typep fv 'tsar-chunks)
          (typep fv '(simple-array fixnum 1))
          (typep s '(simple-array character 1))
          (typep s 'tsar-chunks)
          (typep (make-array '(2 2)) '(simple-array t 1))
          (typep (make-array 3 :fill-pointer 2) '(simple-array t 1))
          (typep 5 'tsar-chunks)
          (typep nil '(simple-array t 1))))
  (t t nil t t nil nil nil nil nil))

;;; The answer follows a DEFTYPE that is redefined between two tests of the same type.
(deftest typep-simple-array-rank-form.deftype-redefined
  (let ((fv (make-array 3 :element-type 'fixnum :initial-element 0))
        (dv (make-array 3 :element-type 'double-float :initial-element 0d0)))
    (let ((a (list (typep fv '(simple-array tsar-elt 1)) (typep dv '(simple-array tsar-elt 1)))))
      (eval '(deftype tsar-elt () 'double-float))
      (let ((b (list (typep fv '(simple-array tsar-elt 1)) (typep dv '(simple-array tsar-elt 1)))))
        (eval '(deftype tsar-elt () 'fixnum))
        (list a b))))
  ((t nil) (nil t)))

(defstruct (tsar-cache (:constructor make-tsar-cache (n &aux (chunks (make-array n :initial-element 0)))))
  (chunks nil :type tsar-chunks))

;;; A structure whose slot has the rank-form type is made without a general TYPEP of the slot value: the
;;; count of general interpretations does not move over a thousand constructions (before: one each, the
;;; 20 to 60 times slower structure).
(defun tsar-general () (dotnet:static "DotCL.Runtime" "TypepGeneralCallCount"))

(deftest typep-simple-array-rank-form.slot-check-is-not-slow
  (progn
    (dotimes (i 10) (make-tsar-cache 1))
    (let ((g0 (tsar-general)))
      (dotimes (i 1000) (make-tsar-cache 1))
      (- (tsar-general) g0)))
  0)
