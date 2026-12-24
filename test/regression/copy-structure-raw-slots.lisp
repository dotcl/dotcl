;;; COPY-STRUCTURE of a structure with more raw (typed) slots than fit inline copies the raw words and the
;;; boxed slots as they are; the copy shares no storage with the original and keeps every slot's type.

(defstruct (csr (:conc-name csr-))
  (a 0 :type fixnum) (b 0 :type fixnum) (c 0 :type fixnum) (d 0 :type fixnum)
  (e 0d0 :type double-float) (f 0d0 :type double-float) (g nil) (h nil))

(deftest copy-structure-raw-slots.values-and-independence
  (let* ((o (make-csr :a 1 :b -2 :c most-positive-fixnum :d 4 :e 1.5d0 :f -0.25d0 :g "s" :h '(1 2)))
         (c (copy-csr o)))
    (setf (csr-a c) 100 (csr-e c) 9d0 (csr-g c) :new)
    (list (list (csr-a o) (csr-b o) (csr-c o) (csr-d o) (csr-e o) (csr-f o) (csr-g o) (csr-h o))
          (list (csr-a c) (csr-b c) (csr-c c) (csr-d c) (csr-e c) (csr-f c) (csr-g c) (csr-h c))
          (eq (csr-h o) (csr-h c))))
  ((1 -2 #.most-positive-fixnum 4 1.5d0 -0.25d0 "s" (1 2))
   (100 -2 #.most-positive-fixnum 4 9d0 -0.25d0 :new (1 2))
   t))

(deftest copy-structure-raw-slots.generic-and-mutating-the-original
  (let* ((o (make-csr :a 7 :e 2d0))
         (c (copy-structure o)))
    (setf (csr-a o) 8 (csr-e o) 3d0)
    (list (csr-a c) (csr-e c) (typep c 'csr) (csr-a o) (csr-e o)))
  (7 2d0 t 8 3d0))

(deftest copy-structure-raw-slots.type-still-checked
  (let ((c (copy-csr (make-csr :a 1))))
    (handler-case (progn (setf (csr-a c) "x") :no-error) (type-error () :type-error)))
  :type-error)
