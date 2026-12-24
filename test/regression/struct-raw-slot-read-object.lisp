;;; A fixnum or double slot of a structure, read where a general value is wanted (passed on, stored, put in a list): the
;;; slot is raw in the instance and is boxed on the way out. Every kind of slot, an included structure, a read of the wrong
;;; type, a write and a read again, and a redefinition of the same structure. The answers are those of SBCL.

(defstruct (sro (:constructor make-sro (a b c d e))) (a 0 :type fixnum) (b 0d0 :type double-float) (c nil) (d 0f0 :type single-float) (e 0 :type (unsigned-byte 64)))
(defstruct (sro-sub (:include sro) (:constructor make-sro-sub (a b c d e f))) (f 0 :type fixnum))
(defstruct (sro-boxed (:constructor make-sro-boxed (p q))) p q)
(defstruct (sro-many (:constructor make-sro-many (a b c d e f g)))
  (a 0 :type fixnum) (b 0 :type fixnum) (c 0 :type fixnum) (d 0 :type fixnum) (e 0 :type fixnum) (f 0d0 :type double-float) (g nil))

(defun %sro-read (s) (declare (type sro s)) (list (sro-a s) (sro-b s) (sro-c s) (sro-d s) (sro-e s)))
(defun %sro-read-untyped (s) (list (sro-a s) (sro-b s) (sro-c s) (sro-d s) (sro-e s)))
(defun %sro-pass (s) (declare (type sro s)) (let ((r nil)) (dotimes (i 3) (setq r (sro-a s))) (list r (sro-b s))))
(defun %sro-many-read (s) (declare (type sro-many s)) (list (sro-many-a s) (sro-many-b s) (sro-many-c s) (sro-many-d s) (sro-many-e s) (sro-many-f s) (sro-many-g s)))

(deftest struct-raw-slot-read-object.each-kind-of-slot
  (list (%sro-read (make-sro 5 2.5d0 'x 1.5f0 18446744073709551615)) (%sro-read-untyped (make-sro -7 -0.0d0 nil -2.5f0 0))
        (%sro-read (make-sro -4611686018427387904 1d300 "s" 3f10 12345678901234567890)) (%sro-pass (make-sro 9 4.5d0 nil 0f0 0)))
  ((5 2.5d0 X 1.5 18446744073709551615) (-7 -0.0d0 NIL -2.5 0) (-4611686018427387904 1.0d300 "s" 3.0e10 12345678901234567890) (9 4.5d0)))

(deftest struct-raw-slot-read-object.included-structure
  (list (%sro-read (make-sro-sub 1 2d0 3 4f0 5 6)) (%sro-read-untyped (make-sro-sub 10 20d0 30 40f0 50 60))
        (sro-a (make-sro-sub 11 2d0 3 4f0 5 6)) (sro-sub-f (make-sro-sub 1 2d0 3 4f0 5 66)))
  ((1 2.0d0 3 4.0 5) (10 20.0d0 30 40.0 50) 11 66))

(deftest struct-raw-slot-read-object.boxed-only-and-many-raw
  (list (list (sro-boxed-p (make-sro-boxed 1 2)) (sro-boxed-q (make-sro-boxed 1 2)))
        (%sro-many-read (make-sro-many 1 -2 3 -4 5 6.5d0 'g)) (%sro-many-read (make-sro-many 0 0 0 0 0 0d0 nil)))
  ((1 2) (1 -2 3 -4 5 6.5d0 G) (0 0 0 0 0 0.0d0 NIL)))

(deftest struct-raw-slot-read-object.wrong-type-and-write-then-read
  (list (handler-case (%sro-read-untyped (make-sro-boxed 1 2)) (type-error () :type-error))
        (handler-case (%sro-read-untyped 5) (type-error () :type-error))
        (handler-case (%sro-read-untyped nil) (type-error () :type-error))
        (let ((s (make-sro 1 2d0 3 4f0 5))) (setf (sro-a s) 40 (sro-b s) 5.5d0 (sro-c s) 'z) (incf (sro-a s) 2) (%sro-read s))
        (handler-case (let ((s (make-sro 1 2d0 3 4f0 5))) (setf (sro-a s) 1.5) (%sro-read s)) (type-error () :type-error)))
  (:TYPE-ERROR :TYPE-ERROR :TYPE-ERROR (42 5.5d0 Z 4.0 5) :TYPE-ERROR))

(deftest struct-raw-slot-read-object.same-definition-evaluated-again
  (let ((s (make-sro 8 9d0 'k 1f0 2)))
    (eval '(defstruct (sro (:constructor make-sro (a b c d e))) (a 0 :type fixnum) (b 0d0 :type double-float) (c nil) (d 0f0 :type single-float) (e 0 :type (unsigned-byte 64))))
    (list (%sro-read s) (%sro-read (make-sro 1 2d0 3 4f0 5))))
  ((8 9.0d0 K 1.0 2) (1 2.0d0 3 4.0 5)))
