;;; Reading and writing the boxed slots of every representation of a structure (the array form with
;;; five or more slots, up to four boxed slots, up to four slots some of them raw, all raw), from code
;;; compiled after the same slots were read through the accessor functions many times. The kinds are
;;; told apart by type tests inlined into compiled code; one of them once answered wrongly for a plain
;;; five-slot LispStructR (see struct-slot-jit-second-digest.lisp).

(defstruct (ssk-small (:constructor make-ssk-small ())) (a 1) (b 2))
(defstruct (ssk-raw3 (:constructor make-ssk-raw3 ())) (n 7 :type fixnum) (s "x") (m 9 :type fixnum))
(defstruct (ssk-rawall (:constructor make-ssk-rawall ())) (n 3 :type fixnum) (m 4 :type fixnum))
(defstruct (ssk-five (:constructor make-ssk-five ())) (n 5 :type fixnum) (b1 "one") (m 6 :type fixnum) (b2 "two") (b3 "three"))
(defstruct (ssk-big (:constructor make-ssk-big ())) (a 1) (b 2) (c 3) (d 4) (e 5) (f 6))

(defun ssk-warm (objs accessors n)
  (declare (fixnum n))
  (let ((x 0))
    (dotimes (i n)
      (dolist (o objs) (dolist (f accessors) (when (funcall f o) (incf x)))))
    x))

(deftest-compiled-only struct-slot-kinds.read-after-warming
  (let ((small (make-ssk-small)) (raw3 (make-ssk-raw3)) (five (make-ssk-five)) (big (make-ssk-big)))
    (ssk-warm (list small) (list #'ssk-small-a #'ssk-small-b) 20000)
    (ssk-warm (list raw3) (list #'ssk-raw3-s) 20000)
    (ssk-warm (list five) (list #'ssk-five-b1 #'ssk-five-b3) 20000)
    (ssk-warm (list big) (list #'ssk-big-f) 20000)
    (let ((fresh (compile nil '(lambda (a b c d)
                                 (list (ssk-small-b a) (ssk-raw3-s b) (ssk-five-b3 c) (ssk-big-f d)
                                       (ssk-raw3-m b) (ssk-five-m c))))))
      (funcall fresh small raw3 five big)))
  (2 "x" "three" 6 9 6))

(deftest struct-slot-kinds.write
  (let ((five (make-ssk-five)) (raw3 (make-ssk-raw3)) (small (make-ssk-small)))
    (setf (ssk-five-b3 five) "new" (ssk-raw3-s raw3) :s (ssk-small-b small) 20)
    (list (ssk-five-b3 five) (ssk-five-b1 five) (ssk-raw3-s raw3) (ssk-small-b small)))
  ("new" "one" :s 20))
