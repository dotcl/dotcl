;;; (INCF (ACCESSOR X) [DELTA]) / DECF on a FIXNUM structure slot, as a statement (its value
;;; unused) and X and DELTA plain variables or numbers, is the typed read, add and store of
;;; (SETF (ACCESSOR X) (+ (ACCESSOR X) DELTA)): no call that boxes the new value. Everything else
;;; (the value used, a computed object or delta) keeps the one-call primitive.

(setf dotcl:*save-sil* t)

(defstruct (sis (:conc-name sis-)) (n 0 :type fixnum) (m 0 :type fixnum) (name nil))
(defstruct (sis2 (:include sis) (:conc-name sis2-)) (extra 0 :type fixnum))
(defstruct (sis-nc (:conc-name nil)) (sisnc-a 0 :type fixnum))
(defstruct (sis-ro (:conc-name sisro-)) (k 0 :type fixnum :read-only t))
(defstruct (sis-list (:type list) (:conc-name sisl-)) (c 0 :type fixnum))
(defstruct (sis-vec (:type vector) (:conc-name sisv-)) (c 0 :type fixnum))

(defun sis-stmt-incf (s) (declare (type sis s)) (incf (sis-n s)) nil)
(defun sis-stmt-decf (s) (declare (type sis s)) (decf (sis-n s)) nil)
(defun sis-stmt-incf-var (s k) (declare (type sis s) (fixnum k)) (incf (sis-n s) k) nil)
(defun sis-stmt-incf-undeclared (s) (incf (sis-n s) 3) nil)
(defun sis-value-incf (s) (declare (type sis s)) (incf (sis-n s)))

(deftest-emitting-only struct-slot-incf-statement.sil-has-no-primitive-call
  (flet ((has (f) (let ((s (%flat-text (dotcl:function-sil f)))) (and (or (search "StructIncf" s) (search "StructDecf" s)) t))))
    (list (has #'sis-stmt-incf) (has #'sis-stmt-decf) (has #'sis-stmt-incf-var)
          (has #'sis-stmt-incf-undeclared) (has #'sis-value-incf)))
  (nil nil nil nil t))

(deftest struct-slot-incf-statement.values
  (let ((s (make-sis :n 10)))
    (sis-stmt-incf s) (sis-stmt-incf s) (sis-stmt-decf s) (sis-stmt-incf-var s 5) (sis-stmt-incf-undeclared s)
    (list (sis-n s) (sis-value-incf s) (sis-n s)))
  (19 20 20))

(deftest struct-slot-incf-statement.delta-forms
  (let ((s (make-sis :n 1)) (k 4))
    (incf (sis-n s) k) (decf (sis-n s) 2) (incf (sis-n s) (* k 2)) (decf (sis-n s) -3)
    (sis-n s))
  14)

(deftest struct-slot-incf-statement.evaluated-once
  (let ((s (make-sis)) (calls 0))
    (flet ((get-s () (incf calls) s))
      (incf (sis-n (get-s)))
      (incf (sis-n (get-s)) 2)
      (list calls (sis-n s))))
  (2 3))

(deftest struct-slot-incf-statement.overflow-is-a-type-error
  (let ((s (make-sis :n most-positive-fixnum)))
    (list (handler-case (progn (incf (sis-n s)) :no-error) (type-error () :type-error))
          (sis-n s)
          (let ((s2 (make-sis :n most-negative-fixnum)))
            (handler-case (progn (decf (sis-n s2)) :no-error) (type-error () :type-error)))))
  (:type-error #.most-positive-fixnum :type-error))

(deftest struct-slot-incf-statement.non-number-delta
  (let ((s (make-sis)) (k 'x))
    (handler-case (progn (incf (sis-n s) k) :no-error) (error () :error)))
  :error)

(deftest struct-slot-incf-statement.include-and-conc-name
  (let ((a (make-sis2 :n 1 :extra 2)) (b (make-sis-nc)))
    (incf (sis-n a)) (incf (sis2-extra a) 5) (incf (sis2-n a) 10) (incf (sisnc-a b)) (decf (sisnc-a b) 3)
    (list (sis-n a) (sis2-extra a) (sisnc-a b)))
  (12 7 -2))

(deftest struct-slot-incf-statement.list-and-vector-structures
  (let ((l (make-sis-list)) (v (make-sis-vec)))
    (incf (sisl-c l)) (incf (sisl-c l) 4) (incf (sisv-c v) 2) (decf (sisv-c v))
    (list (sisl-c l) (sisv-c v) l (coerce v (quote list))))
  (5 1 (5) (1)))

(deftest struct-slot-incf-statement.read-only-slot-is-refused
  (handler-case (progn (eval '(let ((r (make-sis-ro))) (incf (sisro-k r)) r)) :no-error)
    (error () :error))
  :error)

(deftest struct-slot-incf-statement.other-places-unchanged
  (let ((s (make-sis)) (a (make-array 3 :initial-element 0)) (h (make-hash-table)) (l (list 1 2)))
    (incf (sis-m s) 5) (incf (aref a 1) 2) (incf (gethash 'k h 0) 7) (incf (car l) 10)
    (list (sis-m s) (aref a 1) (gethash 'k h) (car l)))
  (5 2 7 11))
