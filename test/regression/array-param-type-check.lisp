;;; A parameter declared (ARRAY et (*)), (ARRAY et), (VECTOR et) or (VECTOR) is checked at entry from the
;;; element type of the argument, kept per element type name, instead of by the general TYPEP each call.
;;; The answer is the one TYPEP gives, for simple and non-simple vectors, strings, multi-dimensional
;;; arrays and non-arrays, and a failure is the declaration's TYPE-ERROR with the datum.

(deftype apt-octet () '(unsigned-byte 8))
(defun apt-a (v) (declare (type (array (unsigned-byte 8) (*)) v)) (length v))
(defun apt-b (v) (declare (type (vector (unsigned-byte 8)) v)) (length v))
(defun apt-c (v) (declare (type (array t (*)) v)) (length v))
(defun apt-d (v) (declare (type (vector t) v)) (length v))
(defun apt-e (v) (declare (type (array apt-octet (*)) v)) (length v))
(defun apt-f (v) (declare (type (array character (*)) v)) (length v))
(defun apt-g (v) (declare (type (array (unsigned-byte 8)) v)) (array-rank v))
(defun apt-h (v) (declare (type (vector (unsigned-byte 8) 4) v)) (length v))

(defun apt-ok (fn x)
  (handler-case (progn (funcall fn x) t)
    (type-error (c) (if (eq (type-error-datum c) x) nil :wrong-datum))))

(defun apt-objects ()
  (list (make-array 4 :element-type '(unsigned-byte 8) :initial-element 1)
        (make-array 4 :element-type '(unsigned-byte 8) :fill-pointer 2 :initial-element 1)
        (make-array 4 :element-type '(unsigned-byte 8) :adjustable t :initial-element 1)
        (make-array 4 :element-type '(unsigned-byte 16) :initial-element 1)
        (make-array 4 :initial-element 1)
        (make-array 4 :adjustable t :fill-pointer 3 :initial-element 1)
        (make-array '(2 2) :element-type '(unsigned-byte 8) :initial-element 1)
        (make-array '(2 2) :initial-element 1)
        (make-array 4 :element-type 'character :initial-element #\a)
        (make-array 4 :element-type 'character :fill-pointer 2 :initial-element #\a)
        "abcd" (make-array 4 :element-type 'bit) (list 1 2) 5 nil 'sym #(1 2 3 4) (vector)))

(deftest array-param-type-check.same-as-typep
  (loop for (fn . ty) in `((apt-a . (array (unsigned-byte 8) (*))) (apt-b . (vector (unsigned-byte 8)))
                           (apt-c . (array t (*))) (apt-d . (vector t)) (apt-e . (array apt-octet (*)))
                           (apt-f . (array character (*))) (apt-g . (array (unsigned-byte 8)))
                           (apt-h . (vector (unsigned-byte 8) 4)))
        always (loop for o in (apt-objects)
                     always (eq (apt-ok fn o) (and (typep o ty) t))))
  t)

(deftest array-param-type-check.repeated-calls
  (let ((v (make-array 4 :element-type '(unsigned-byte 8) :fill-pointer 2 :initial-element 1)))
    (list (loop repeat 5 collect (apt-a v)) (loop repeat 3 collect (apt-ok #'apt-a "abc"))))
  ((2 2 2 2 2) (nil nil nil)))

(defun apt-loop (v) (declare (type (array (unsigned-byte 8) (*)) v)) (aref v 0))

(deftest-compiled-only array-param-type-check.no-allocation
  (let ((v (make-array 4 :element-type '(unsigned-byte 8) :initial-element 1)))
    (apt-loop v)
    (flet ((run () (dotimes (i 20000) (apt-loop v))))
      ;; about 100 bytes a call before; none now
      (< (min-allocated-bytes #'run) 20000)))
  t)
