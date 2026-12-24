;;; A class object is a type specifier, so it is accepted as the :ELEMENT-TYPE of
;;; MAKE-ARRAY and the argument of UPGRADED-ARRAY-ELEMENT-TYPE; it names its class.

(defclass %aetc-point () ())

(deftest array-element-type-class-object.user-class-is-general
  (let ((a (make-array 3 :element-type (find-class '%aetc-point) :initial-element nil)))
    (list (length a) (array-element-type a)))
  (3 t))

(deftest array-element-type-class-object.character-class
  (let ((a (make-array 2 :element-type (find-class 'character) :initial-element #\x)))
    (list (array-element-type a) (char a 1)))
  (character #\x))

(deftest array-element-type-class-object.upgraded
  (list (upgraded-array-element-type (find-class '%aetc-point))
        (upgraded-array-element-type (find-class 'character)))
  (t character))

(deftest array-element-type-class-object.symbol-names-still-work
  (list (array-element-type (make-array 2 :element-type 'character))
        (array-element-type (make-array 2 :element-type '%aetc-point)))
  (character t))

(deftest array-element-type-class-object.non-type-refused
  (handler-case (progn (make-array 2 :element-type 5) :no-error)
    (type-error () :type-error))
  :type-error)
