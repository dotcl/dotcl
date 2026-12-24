;;; (UNSIGNED-BYTE s) takes a non-negative integer or *, (SIGNED-BYTE s) a positive integer or *:
;;; MAKE-ARRAY with any other size in :ELEMENT-TYPE is a TYPE-ERROR, written out or taken from a variable.

(defun %maet-kind (et)
  (handler-case (let ((a (make-array 2 :element-type et)))
                  (list :ok (array-element-type a)))
    (type-error () :type-error)))

(defun %maet-kind-const-ub-1 ()
  (handler-case (progn (make-array 2 :element-type '(unsigned-byte -1)) :ok) (type-error () :type-error)))

(deftest make-array-element-type-size.negative-and-non-integer
  (list (%maet-kind '(unsigned-byte -1)) (%maet-kind '(signed-byte 0)) (%maet-kind '(signed-byte -1))
        (%maet-kind '(unsigned-byte 1.5)) (%maet-kind '(unsigned-byte a)) (%maet-kind-const-ub-1))
  (:type-error :type-error :type-error :type-error :type-error :type-error))

(deftest make-array-element-type-size.valid-sizes
  (list (equal (%maet-kind '(unsigned-byte 1)) '(:ok bit))
        (equal (%maet-kind '(unsigned-byte 8)) '(:ok (unsigned-byte 8)))
        (equal (%maet-kind '(unsigned-byte 64)) '(:ok (unsigned-byte 64)))
        (and (consp (%maet-kind '(unsigned-byte 65))) (eq (car (%maet-kind '(unsigned-byte 65))) :ok))
        (and (consp (%maet-kind '(unsigned-byte *))) (eq (car (%maet-kind '(unsigned-byte *))) :ok))
        (and (consp (%maet-kind '(signed-byte *))) (eq (car (%maet-kind '(signed-byte *))) :ok))
        (and (consp (%maet-kind '(signed-byte 1))) (eq (car (%maet-kind '(signed-byte 1))) :ok))
        (equal (%maet-kind 'unsigned-byte) (%maet-kind t)))
  (t t t t t t t t))

;;; Valid neighbours of the rejected sizes keep working (the array is made; what it upgrades to is not pinned here).
(deftest make-array-element-type-size.boundary-neighbours
  (flet ((ok (et) (and (consp (%maet-kind et)) (eq (car (%maet-kind et)) :ok))))
    (list (ok '(unsigned-byte 0)) (ok '(unsigned-byte 1)) (ok '(unsigned-byte 8)) (ok '(unsigned-byte 64))
          (ok '(unsigned-byte 65)) (ok '(signed-byte 1)) (ok '(integer -1 0)) (ok '(integer 0 0))
          (equal (%maet-kind '(unsigned-byte 1)) '(:ok bit))
          (equal (%maet-kind '(unsigned-byte 8)) '(:ok (unsigned-byte 8)))
          (equal (%maet-kind '(integer 0 0)) '(:ok bit))))
  (t t t t t t t t t t t))
