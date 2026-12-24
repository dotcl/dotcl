;;; TYPEP of (VECTOR et) where ET is a compound specifier that does not name a specialized element type
;;; ((and (integer ..) (satisfies ..)), a DEFTYPE of one, ...): the upgraded element type is looked up once per
;;; specifier and DEFTYPE epoch. The answers (the ones SBCL gives) must not change, and a redefined DEFTYPE must be seen.

(defun %vetm-point-p (p) (and (integerp p) (<= 0 p #x10FFFF)))
(deftype %vetm-point () '(and (integer 0 #x10FFFF) (satisfies %vetm-point-p)))
(deftype %vetm-string () '(vector %vetm-point))

(deftest vector-element-type-upgrade-memo.satisfies-element
  (let ((generic (make-array 3 :initial-contents '(1 2 3)))
        (ub8 (make-array 3 :element-type '(unsigned-byte 8) :initial-element 1))
        (ub32 (make-array 3 :element-type '(unsigned-byte 32) :initial-element 1)))
    (loop repeat 3
          collect (list (typep generic '%vetm-string) (typep ub8 '%vetm-string) (typep ub32 '%vetm-string)
                        (typep "abc" '%vetm-string) (typep 5 '%vetm-string) (typep nil '%vetm-string))))
  ((nil nil nil nil nil nil) (nil nil nil nil nil nil) (nil nil nil nil nil nil)))

(deftype %vetm-elt () '(integer 0 255))

(deftest vector-element-type-upgrade-memo.deftype-redefinition-is-seen
  (let ((ub8 (make-array 2 :element-type '(unsigned-byte 8) :initial-element 1))
        (ub16 (make-array 2 :element-type '(unsigned-byte 16) :initial-element 1)))
    (let ((before (list (typep ub8 '(vector %vetm-elt)) (typep ub16 '(vector %vetm-elt))
                        (typep ub8 '(vector %vetm-elt)) (typep ub16 '(vector %vetm-elt)))))
      (deftype %vetm-elt () '(integer 0 65535))
      (list before (list (typep ub8 '(vector %vetm-elt)) (typep ub16 '(vector %vetm-elt))))))
  ((t nil t nil) (nil t)))

(deftest vector-element-type-upgrade-memo.compound-specifiers
  (list (typep (make-array 2 :element-type 'bit) '(vector (member 0 1)))
        (typep (make-array 2 :element-type '(unsigned-byte 8)) '(vector (or (integer 0 9) (integer 100 200))))
        (typep (make-array 2 :element-type '(unsigned-byte 8)) '(vector (and (integer 0 255) (satisfies integerp))))
        (typep (make-array 2) '(vector (or null symbol)))
        (typep (make-string 2) '(vector (member #\a #\b)))
        (typep (make-array 2 :element-type '(unsigned-byte 8)) '(vector (or null symbol))))
  (t t t t nil nil))
