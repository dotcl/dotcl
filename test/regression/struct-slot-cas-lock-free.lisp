;;; dotcl:compare-and-swap / atomic-incf / atomic-decf of a structure accessor or an SVREF are lock-free: the slot is swapped
;;; in place whatever the structure keeps its slots in (boxed fields, raw fixnum and double cells, an array of five or more
;;; slots), the comparison is EQL, the prior value comes back, an object of another structure is a TYPE-ERROR, and threads that
;;; all add to one slot lose no update.

(require "dotcl-thread")

(defstruct %sc-boxed a b)
(defstruct %sc-raw (n 0 :type fixnum) (d 0d0 :type double-float) tag)
(defstruct %sc-wide s0 s1 s2 s3 s4 s5)
(defstruct %sc-other x)

(deftest struct-cas-boxed-success-failure-and-eql
  (let ((s (make-%sc-boxed :a 1 :b (expt 10 30))) (big (expt 10 30)))
    (list (dotcl:compare-and-swap (%sc-boxed-a s) 1 2) (%sc-boxed-a s)
          (dotcl:compare-and-swap (%sc-boxed-a s) 99 3) (%sc-boxed-a s)
          (dotcl:compare-and-swap (%sc-boxed-b s) (* 10 (expt 10 29)) :new) (%sc-boxed-b s)
          (eql big (expt 10 30))))
  (1 2 2 2 1000000000000000000000000000000 :NEW T))

(deftest struct-cas-raw-fixnum-and-double-slots
  (let ((s (make-%sc-raw :n 5 :d 1.5d0 :tag :t)))
    (list (dotcl:compare-and-swap (%sc-raw-n s) 5 6) (%sc-raw-n s)
          (dotcl:compare-and-swap (%sc-raw-n s) 5 7) (%sc-raw-n s)
          (dotcl:compare-and-swap (%sc-raw-d s) 1.5d0 2.5d0) (%sc-raw-d s)
          (dotcl:compare-and-swap (%sc-raw-d s) 1.5d0 9d0) (%sc-raw-d s)
          (dotcl:compare-and-swap (%sc-raw-tag s) :t :u) (%sc-raw-tag s)
          (let ((big (* 1000 1000 1000))) (dotcl:compare-and-swap (%sc-raw-n s) 6 big) (%sc-raw-n s))))
  (5 6 6 6 1.5d0 2.5d0 2.5d0 2.5d0 :T :U 1000000000))

(deftest struct-cas-wide-structure
  (let ((s (make-%sc-wide :s0 0 :s5 :last)))
    (list (dotcl:compare-and-swap (%sc-wide-s5 s) :last :done) (%sc-wide-s5 s)
          (dotcl:compare-and-swap (%sc-wide-s0 s) 0 1) (%sc-wide-s0 s)
          (dotcl:compare-and-swap (%sc-wide-s3 s) nil :x) (%sc-wide-s3 s)))
  (:LAST :DONE 0 1 NIL :X))

(deftest struct-atomic-incf-decf-return-the-new-value
  (let ((b (make-%sc-boxed :a 10)) (r (make-%sc-raw :n 100 :d 0.5d0)))
    (list (dotcl:atomic-incf (%sc-boxed-a b)) (dotcl:atomic-incf (%sc-boxed-a b) 5) (dotcl:atomic-decf (%sc-boxed-a b) 2)
          (dotcl:atomic-incf (%sc-raw-n r) 10) (dotcl:atomic-decf (%sc-raw-n r)) (%sc-raw-n r)
          (dotcl:atomic-incf (%sc-raw-d r) 0.25d0) (%sc-raw-d r)
          (dotcl:atomic-incf (%sc-boxed-a b) (expt 10 20))))
  (11 16 14 110 109 109 0.75d0 0.75d0 100000000000000000014))

(deftest struct-cas-wrong-structure-is-a-type-error
  (let ((o (make-%sc-other :x 1)))
    (list (handler-case (dotcl:compare-and-swap (%sc-boxed-a o) 1 2) (type-error () :type-error))
          (handler-case (dotcl:atomic-incf (%sc-raw-n o)) (type-error () :type-error))
          (handler-case (dotcl:compare-and-swap (%sc-boxed-a 5) 1 2) (type-error () :type-error))
          (%sc-other-x o)))
  (:TYPE-ERROR :TYPE-ERROR :TYPE-ERROR 1))

(deftest svref-cas-and-incf
  (let ((v (vector 1 nil (expt 10 25) 3.5d0)))
    (list (dotcl:compare-and-swap (svref v 0) 1 2) (svref v 0)
          (dotcl:compare-and-swap (svref v 1) nil :set) (svref v 1)
          (dotcl:compare-and-swap (svref v 2) (* (expt 10 5) (expt 10 20)) 0) (svref v 2)
          (dotcl:compare-and-swap (svref v 3) 3.5d0 4.5d0) (svref v 3)
          (dotcl:atomic-incf (svref v 0) 10) (dotcl:atomic-decf (svref v 0) 2) (svref v 0)
          (handler-case (dotcl:compare-and-swap (svref v 9) 1 2) (error () :error))
          (handler-case (dotcl:atomic-incf (svref "abc" 0)) (error () :error))))
  (1 2 NIL :SET 10000000000000000000000000 0 3.5d0 4.5d0 12 10 10 :ERROR :ERROR))

(defvar *%sc-shared-boxed* (make-%sc-boxed :a 0))
(defvar *%sc-shared-raw* (make-%sc-raw :n 0))
(defvar *%sc-shared-vec* (vector 0))
(deftest struct-atomic-no-lost-updates
  (progn
    (setf *%sc-shared-boxed* (make-%sc-boxed :a 0) *%sc-shared-raw* (make-%sc-raw :n 0) *%sc-shared-vec* (vector 0))
    (let ((threads
            (loop repeat 4
                  collect (dotcl-thread:make-thread
                           (lambda ()
                             (dotimes (i 5000)
                               (dotcl:atomic-incf (%sc-boxed-a *%sc-shared-boxed*))
                               (dotcl:atomic-incf (%sc-raw-n *%sc-shared-raw*))
                               (dotcl:atomic-incf (svref *%sc-shared-vec* 0))
                               (loop for old = (%sc-boxed-b *%sc-shared-boxed*)
                                     until (eql (dotcl:compare-and-swap (%sc-boxed-b *%sc-shared-boxed*) old (1+ (or old 0))) old))))))))
      (dolist (th threads) (dotcl-thread:thread-join th)))
    (list (%sc-boxed-a *%sc-shared-boxed*) (%sc-raw-n *%sc-shared-raw*) (svref *%sc-shared-vec* 0) (%sc-boxed-b *%sc-shared-boxed*)))
  (20000 20000 20000 20000))
