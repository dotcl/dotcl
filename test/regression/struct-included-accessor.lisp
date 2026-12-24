;;; The accessor of an included structure applied to an instance of a structure that includes it (one, two
;;; or three levels down) reads and writes the slot in place, as it does on an instance of its own type;
;;; an instance of an unrelated structure, a non-structure or a parent instance is still a type error.

(defstruct (sia-base (:constructor nil) (:copier nil)) (expr nil :read-only t) (pos 0 :type (or function (integer 0 1000000))) (detail nil))
(defstruct (sia-mid (:include sia-base) (:constructor make-sia-mid (expr pos detail extra)) (:copier nil)) extra)
(defstruct (sia-leaf (:include sia-mid) (:constructor make-sia-leaf (expr pos detail extra more)) (:copier nil)) more)
(defstruct (sia-deep (:include sia-leaf) (:constructor make-sia-deep (expr pos detail extra more deeper)) (:copier nil)) deeper)
(defstruct sia-other pos)

(defun sia-err (thunk) (handler-case (progn (funcall thunk) :no-error) (type-error () :type-error)))

(deftest struct-included-accessor.read
  (let ((m (make-sia-mid 'e 5 :d :x)) (l (make-sia-leaf 'e2 7 :d2 :x2 :m)) (d (make-sia-deep 'e3 9 :d3 :x3 :m3 :dd)))
    (list (sia-base-expr m) (sia-base-pos m) (sia-base-detail m) (sia-mid-extra l) (sia-base-pos l)
          (sia-base-expr d) (sia-base-pos d) (sia-mid-extra d) (sia-leaf-more d) (sia-deep-deeper d)))
  (e 5 :d :x2 7 e3 9 :x3 :m3 :dd))

(deftest struct-included-accessor.write
  (let ((m (make-sia-mid 'e 5 :d :x)) (d (make-sia-deep 'e3 9 :d3 :x3 :m3 :dd)))
    (setf (sia-base-pos m) 11 (sia-base-detail m) :new (sia-base-pos d) 12 (sia-mid-extra d) :ex)
    (list (sia-base-pos m) (sia-base-detail m) (sia-base-pos d) (sia-mid-extra d) (sia-deep-deeper d)))
  (11 :new 12 :ex :dd))

(deftest struct-included-accessor.slot-type-still-checked
  (let ((m (make-sia-mid 'e 5 :d :x)))
    (list (sia-err (lambda () (setf (sia-base-pos m) "no")))
          (sia-err (lambda () (setf (sia-base-pos m) -1)))
          (progn (setf (sia-base-pos m) #'car) (eq (sia-base-pos m) #'car))))
  (:type-error :type-error t))

(deftest struct-included-accessor.wrong-object
  (let ((m (make-sia-mid 'e 5 :d :x)))
    (list (sia-err (lambda () (sia-base-pos (make-sia-other :pos 1))))
          (sia-err (lambda () (sia-base-pos 5)))
          (sia-err (lambda () (sia-base-pos nil)))
          (sia-err (lambda () (sia-leaf-more m)))
          (sia-err (lambda () (setf (sia-base-pos (make-sia-other :pos 1)) 3)))))
  (:type-error :type-error :type-error :type-error :type-error))

(defun sia-sum (items) (let ((s 0)) (declare (fixnum s)) (dolist (x items s) (incf s (sia-base-pos x)))))

(deftest struct-included-accessor.loop
  (sia-sum (list (make-sia-mid 'a 1 nil nil) (make-sia-leaf 'b 2 nil nil nil) (make-sia-deep 'c 3 nil nil nil nil)
                 (make-sia-mid 'd 4 nil nil)))
  10)
