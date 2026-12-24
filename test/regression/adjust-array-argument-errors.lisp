;;; ADJUST-ARRAY and MAKE-ARRAY argument errors CLHS 15.2 / 15.1 make (SBCL signals them): a fill
;;; pointer beyond the new size, wrong-shape :initial-contents, :initial-element with
;;; :initial-contents, an :element-type that is not the array's, a :displaced-to of another
;;; element type, a non-type :element-type. Near-valid calls keep working.

(defun %aae-norm (v)
  (cond ((stringp v) v)
        ((arrayp v) (loop for i below (length (array-dimensions v)) collect (array-dimension v i) into d
                          finally (return (list* :array d (loop for j below (array-total-size v) collect (row-major-aref v j))))))
        ((consp v) (mapcar (function %aae-norm) v))
        (t v)))

(defmacro %aae (form)
  `(handler-case (list :ok (%aae-norm ,form)) (error () (list :error))))

(defun %aae-adj (n &rest keys)
  (let ((a (make-array 5 :adjustable t :fill-pointer 4 :initial-element 0)))
    (list (apply #'adjust-array a n keys) (array-total-size a) (fill-pointer a))))

(deftest adjust-array-argument-errors.fill-pointer
  (list (%aae (%aae-adj 3 :fill-pointer 4))
        (%aae (%aae-adj 3 :fill-pointer -1))
        (%aae (%aae-adj 3 :fill-pointer 3))
        (%aae (%aae-adj 6 :fill-pointer 6))
        (%aae (%aae-adj 6 :fill-pointer t))
        (%aae (%aae-adj 6 :fill-pointer 0)))
  ((:error) (:error)
   (:ok ((:array (3) 0 0 0) 3 3)) (:ok ((:array (6) 0 0 0 0 0 nil) 6 6)) (:ok ((:array (6) 0 0 0 0 0 nil) 6 6)) (:ok ((:array (6) 0 0 0 0 0 nil) 6 0))))

(deftest adjust-array-argument-errors.contents
  (list (%aae (adjust-array (make-array 3 :adjustable t :initial-element 1) 5 :initial-contents '(a b)))
        (%aae (adjust-array (make-array 3 :adjustable t :initial-element 1) 3 :initial-contents '(a b c d)))
        (%aae (adjust-array (make-array 3 :adjustable t :initial-element 1) 5
                            :initial-element 0 :initial-contents '(a b c d e)))
        (%aae (adjust-array (make-array '(2 2) :adjustable t :initial-element 0) '(2 2)
                            :initial-contents '((1 2) (3))))
        (%aae (adjust-array (make-array 3 :adjustable t :initial-element 1) 5 :initial-contents '(a b c d e)))
        (%aae (adjust-array (make-array 3 :adjustable t :initial-element 1) 0 :initial-contents '()))
        (%aae (adjust-array (make-array '(2 2) :adjustable t :initial-element 0) '(2 2)
                            :initial-contents '((1 2) (3 4))))
        (%aae (adjust-array (make-array 3 :initial-element 1) 2 :initial-contents #(x y))))
  ((:error) (:error) (:error) (:error)
   (:ok (:array (5) a b c d e)) (:ok (:array (0))) (:ok (:array (2 2) 1 2 3 4)) (:ok (:array (2) x y))))

(deftest adjust-array-argument-errors.element-type
  (list (%aae (adjust-array (make-array 3 :adjustable t :element-type 'fixnum :initial-element 0) 5
                            :element-type 'character))
        (%aae (adjust-array (make-array 3 :adjustable t :element-type 'fixnum :initial-element 0) 5
                            :element-type 'fixnum :initial-element 1))
        (%aae (adjust-array (make-array 3 :adjustable t :element-type 'character :initial-element #\a) 4
                            :element-type 'base-char :initial-element #\b))
        (%aae (adjust-array (make-array 3 :adjustable t :element-type 'fixnum :initial-element 0) 5
                            :element-type '(signed-byte 62) :initial-element 1)))
  ((:error) (:ok (:array (5) 0 0 0 1 1)) (:ok "aaab") (:ok (:array (5) 0 0 0 1 1))))

(deftest adjust-array-argument-errors.make-array
  (list (%aae (make-array 3 :element-type 'character :displaced-to (make-array 5 :element-type 'fixnum :initial-element 0)))
        (%aae (make-array 3 :element-type 'bit :displaced-to (make-array 5 :element-type 'fixnum :initial-element 0)))
        (%aae (make-array 3 :element-type 5))
        (%aae (upgraded-array-element-type 5))
        (%aae (length (make-array 3 :element-type 'fixnum :displaced-to (make-array 5 :element-type 'fixnum :initial-element 0))))
        (%aae (length (make-array 3 :displaced-to (make-array 5 :initial-element 0))))
        (%aae (length (make-array 3 :element-type 'character :displaced-to (make-string 5))))
        (%aae (upgraded-array-element-type 'fixnum)))
  ((:error) (:error) (:error) (:error) (:ok 3) (:ok 3) (:ok 3) (:ok fixnum)))
