;;; A parameter declared (ARRAY et (*)), (ARRAY et 1) or (VECTOR et) of a known element type (also through a
;;; DEFTYPE such as nibbles' OCTET-VECTOR) is checked at entry by one element type name compare
;;; (Runtime.CheckArgVector1), non-simple vectors included, not by the general argument check. The
;;; answers are TYPEP's for every kind of object, and a failure is the declaration's TYPE-ERROR.

(setf dotcl:*save-sil* t)
(deftype avac-octet () '(unsigned-byte 8))
(deftype avac-octet-vector () '(array avac-octet (*)))
(defun avac-a (v) (declare (type (array (unsigned-byte 8) (*)) v)) (length v))
(defun avac-b (v) (declare (type (vector (unsigned-byte 8)) v)) (length v))
(defun avac-c (v) (declare (type avac-octet-vector v)) (length v))
(defun avac-d (v) (declare (type (array character (*)) v)) (length v))
(defun avac-e (v) (declare (type (vector t) v)) (length v))
(defun avac-f (v) (declare (type (array (signed-byte 32) 1) v)) (length v))
(defun avac-g (v) (declare (type (vector double-float) v)) (length v))
(defun avac-h (v) (declare (type (array bit (*)) v)) (length v))

(defun avac-objects ()
  (list (make-array 4 :element-type '(unsigned-byte 8) :initial-element 1)
        (make-array 4 :element-type '(unsigned-byte 8) :fill-pointer 2 :initial-element 1)
        (make-array 4 :element-type '(unsigned-byte 8) :adjustable t :initial-element 1)
        (make-array 3 :element-type '(unsigned-byte 8) :displaced-to (make-array 8 :element-type '(unsigned-byte 8)))
        (make-array 4 :element-type '(unsigned-byte 16) :initial-element 1)
        (make-array 4 :element-type '(signed-byte 32) :initial-element 1)
        (make-array 4 :element-type 'double-float :initial-element 1d0)
        (make-array 4 :initial-element 1) (make-array 4 :adjustable t :fill-pointer 3 :initial-element 1)
        (make-array 4 :element-type 'bit) (make-array 4 :element-type 'character :initial-element #\a)
        (make-array 4 :element-type 'character :fill-pointer 2 :initial-element #\a)
        "abcd" (make-array '(2 2) :element-type '(unsigned-byte 8)) (make-array '(2 2))
        (list 1 2) nil 5 'sym #\a (vector) (make-array 0 :element-type '(unsigned-byte 8))))

(defun avac-ok (fn x)
  (handler-case (progn (funcall fn x) t)
    (type-error (c) (if (eq (type-error-datum c) x) nil :wrong-datum))))

(deftest array-vector-arg-check.same-as-typep
  (loop for (fn . ty) in `((avac-a . (array (unsigned-byte 8) (*))) (avac-b . (vector (unsigned-byte 8)))
                           (avac-c . avac-octet-vector) (avac-d . (array character (*))) (avac-e . (vector t))
                           (avac-f . (array (signed-byte 32) 1)) (avac-g . (vector double-float))
                           (avac-h . (array bit (*))))
        always (loop for o in (avac-objects)
                     always (eq (avac-ok fn o) (and (typep o ty) t))))
  t)

(deftest array-vector-arg-check.repeated-calls
  (let ((v (make-array 4 :element-type '(unsigned-byte 8) :fill-pointer 2 :initial-element 1)))
    (list (loop repeat 5 collect (avac-a v)) (loop repeat 3 collect (avac-ok #'avac-a "abc"))
          (avac-c (make-array 7 :element-type '(unsigned-byte 8))) (avac-ok #'avac-c (make-array 7 :element-type '(unsigned-byte 16)))))
  ((2 2 2 2 2) (nil nil nil) 7 nil))

(deftest-compiled-only array-vector-arg-check.inline
  (flet ((has (needle fn) (and (search needle (%flat-text (dotcl:function-sil fn))) t)))
    (list (has "CheckArgVector1" #'avac-a) (has "CheckArgVector1" #'avac-b) (has "CheckArgVector1" #'avac-c)
          (has "CheckArgVector1" #'avac-d) (has "CheckArgVector1" #'avac-e)
          (has "CheckArgType" #'avac-a) (has "CheckArgType" #'avac-c)))
  (t t t t t nil nil))

(setf dotcl:*save-sil* nil)
