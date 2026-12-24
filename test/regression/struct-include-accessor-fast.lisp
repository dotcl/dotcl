;;; The accessors of an included structure applied to instances of its subtypes, at any depth, read, write and
;;; count in the slots they share, and refuse what is not an instance of the type, as for an instance of the
;;; type itself.

(defstruct sifa-base (n 0 :type fixnum) (d 0d0 :type double-float) (obj nil) (u 0 :type (unsigned-byte 8)))
(defstruct (sifa-d1 (:include sifa-base)) (x 0 :type fixnum))
(defstruct (sifa-d2 (:include sifa-d1)) (y 1.5d0 :type double-float) (z nil))
(defstruct (sifa-d3 (:include sifa-d2)) (w 0))
(defstruct sifa-other (n 0 :type fixnum))

(defun sifa-reads (b) (declare (type sifa-base b)) (list (sifa-base-n b) (sifa-base-d b) (sifa-base-obj b) (sifa-base-u b)))
(defun sifa-writes (b) (declare (type sifa-base b))
  (setf (sifa-base-n b) 7 (sifa-base-d b) 2.5d0 (sifa-base-obj b) :o (sifa-base-u b) 200) (sifa-reads b))
(defun sifa-counts (b) (declare (type sifa-base b))
  (incf (sifa-base-n b)) (incf (sifa-base-n b) 10) (decf (sifa-base-n b) 3) (incf (sifa-base-d b) 0.5d0) (sifa-reads b))

(deftest struct-include-accessor.reads
  (list (sifa-reads (make-sifa-base :n 1 :d 2d0 :obj 'a :u 3))
        (sifa-reads (make-sifa-d1 :n 1 :d 2d0 :obj 'a :u 3 :x 9))
        (sifa-reads (make-sifa-d2 :n 1 :d 2d0 :obj 'a :u 3))
        (sifa-reads (make-sifa-d3 :n 1 :d 2d0 :obj 'a :u 3 :w 4)))
  ((1 2.0d0 a 3) (1 2.0d0 a 3) (1 2.0d0 a 3) (1 2.0d0 a 3)))

(deftest struct-include-accessor.writes
  (list (sifa-writes (make-sifa-base)) (sifa-writes (make-sifa-d1)) (sifa-writes (make-sifa-d2)) (sifa-writes (make-sifa-d3)))
  ((7 2.5d0 :o 200) (7 2.5d0 :o 200) (7 2.5d0 :o 200) (7 2.5d0 :o 200)))

(deftest struct-include-accessor.own-slots-untouched
  (let ((d (make-sifa-d3 :x 5 :y 6d0 :z 'zz :w 'ww)))
    (sifa-writes d)
    (list (sifa-d1-x d) (sifa-d2-y d) (sifa-d2-z d) (sifa-d3-w d)))
  (5 6.0d0 zz ww))

(deftest struct-include-accessor.counts
  (list (sifa-counts (make-sifa-base)) (sifa-counts (make-sifa-d1)) (sifa-counts (make-sifa-d2)) (sifa-counts (make-sifa-d3)))
  ((8 0.5d0 nil 0) (8 0.5d0 nil 0) (8 0.5d0 nil 0) (8 0.5d0 nil 0)))

(deftest struct-include-accessor.type-errors
  (flet ((err (thunk) (handler-case (progn (funcall thunk) :no-error) (type-error () :type-error))))
    (list (err (lambda () (sifa-base-n (make-sifa-other))))
          (err (lambda () (sifa-base-n 5)))
          (err (lambda () (sifa-base-n nil)))
          (err (lambda () (setf (sifa-base-n (make-sifa-other)) 1)))
          (err (lambda () (sifa-d1-x (make-sifa-base))))
          (err (lambda () (sifa-d2-y (make-sifa-d1))))
          (err (lambda () (incf (sifa-base-n (make-sifa-other)))))
          (err (lambda () (sifa-d1-x (make-sifa-d3))))))
  (:type-error :type-error :type-error :type-error :type-error :type-error :type-error :no-error))

(deftest struct-include-accessor.typed-slot-check-kept
  (flet ((err (thunk) (handler-case (progn (funcall thunk) :no-error) (type-error () :type-error))))
    (list (err (lambda () (setf (sifa-base-n (make-sifa-d2)) 1.5)))
          (err (lambda () (setf (sifa-base-u (make-sifa-d3)) 300)))
          (err (lambda () (setf (sifa-base-d (make-sifa-d1)) 1)))))
  (:type-error :type-error :type-error))

(deftest struct-include-accessor.sibling-types
  ;; two subtypes of one base, an accessor of one sibling on the other
  (list (sifa-d1-x (make-sifa-d2 :x 3))
        (handler-case (sifa-d2-y (make-sifa-d1)) (type-error () :type-error)))
  (3 :type-error))
