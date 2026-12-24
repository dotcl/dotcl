;;; A parallel LET is not nested when a macro in an init can read a name it binds.

(deftest let-array-nesting-hidden-read.macrolet
  (macrolet ((m () 'a))
    (let ((a 1))
      (let ((a (make-array 2 :element-type 'fixnum :initial-element 7))
            (b (m)))
        (list (aref a 0) b))))
  (7 1))

(deftest let-array-nesting-hidden-read.symbol-macrolet
  (let ((a 1))
    (symbol-macrolet ((outer a))
      (let ((a (make-array 2 :element-type 'fixnum :initial-element 7))
            (b outer))
        (list (aref a 0) b))))
  (7 1))

(deftest let-array-nesting-hidden-read.plain
  (let ((a (make-array 2 :element-type 'fixnum :initial-element 7))
        (b 3))
    (list (aref a 0) (+ b (aref a 1))))
  (7 10))
