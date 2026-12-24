;;; (integer lo (hi)) and (integer (lo) hi), the exclusive bounds alexandria's ARRAY-INDEX and SBCL's INDEX
;;; use, are tested inline like the inclusive ranges: the slot check of a structure and a TYPEP in a branch
;;; answer as before. Also (typep x '(simple-vector n)) and (typep x 'simple-vector) in a branch.

(deftype xib-index (&optional (length 1000)) `(integer 0 (,length)))
(deftype xib-position () 'xib-index)
(defstruct (xib-a (:constructor make-xib-a (v))) (v 0 :type (or function xib-position)))
(defstruct (xib-b (:constructor make-xib-b (v))) (v 0 :type (integer (0) (10))))
(defstruct (xib-c (:constructor make-xib-c (v))) (v 0 :type (integer (-5) *)))

(defun xib-ok (ctor x)
  (handler-case (progn (funcall ctor x) t)
    (type-error (c) (if (eq (type-error-datum c) x) nil :wrong-datum))))

(deftest exclusive-integer-bound-typep.slot-boundaries
  (list (mapcar (lambda (x) (xib-ok #'make-xib-a x)) (list -1 0 1 999 1000 1001 1.5 nil "s" #'car (expt 2 70)))
        (mapcar (lambda (x) (xib-ok #'make-xib-b x)) (list 0 1 9 10 11 -1 5.0 nil))
        (mapcar (lambda (x) (xib-ok #'make-xib-c x)) (list -6 -5 -4 0 most-positive-fixnum (expt 2 70) nil)))
  ((nil t t t nil nil nil nil nil t nil)
   (nil t t nil nil nil nil nil)
   (nil nil t t t t nil)))

(defun xib-t1 (x) (if (typep x '(integer 0 (10))) :y :n))
(defun xib-t2 (x) (if (typep x '(integer (0) 10)) :y :n))
(defun xib-t3 (x) (if (typep x '(integer (0) (10))) :y :n))
(defun xib-t4 (x) (if (typep x '(integer (5) (5))) :y :n))
(defun xib-t5 (x) (if (typep x '(integer (-9223372036854775808) (9223372036854775807))) :y :n))

(deftest exclusive-integer-bound-typep.typep-forms
  (list (mapcar #'xib-t1 '(-1 0 9 10 11 1.5 nil))
        (mapcar #'xib-t2 '(0 1 10 11))
        (mapcar #'xib-t3 '(0 1 9 10))
        (mapcar #'xib-t4 '(4 5 6))
        (mapcar #'xib-t5 (list most-negative-fixnum (1+ most-negative-fixnum) 0 most-positive-fixnum (1- most-positive-fixnum))))
  ((:n :y :y :n :n :n :n) (:n :y :y :n) (:n :y :y :n) (:n :n :n) (:n :y :y :n :y)))

(defun xib-sv (x) (if (typep x '(simple-vector 3)) :y :n))
(defun xib-sv0 (x) (if (typep x '(simple-vector 0)) :y :n))
(defun xib-sva (x) (if (typep x 'simple-vector) :y :n))

(deftest exclusive-integer-bound-typep.simple-vector-forms
  (let ((fp (make-array 3 :fill-pointer 3 :initial-element 0)) (adj (make-array 3 :adjustable t :initial-element 0)))
    (list (mapcar #'xib-sv (list (vector 1 2 3) (vector 1 2) (vector) "abc" (list 1 2 3) fp adj #*101 nil 7
                                 (make-array 3 :element-type '(unsigned-byte 8))))
          (mapcar #'xib-sv0 (list (vector) (vector 1) ""))
          (mapcar #'xib-sva (list (vector 1) (vector) "abc" fp adj #*101 nil (make-array 3 :element-type 'fixnum)))))
  ((:y :n :n :n :n :n :n :n :n :n :n) (:y :n :n) (:y :y :n :n :n :n :n :n)))
