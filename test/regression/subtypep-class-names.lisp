;;; SUBTYPEP of two names of the program's own classes is the class precedence list.

(defclass stc-a () ())
(defclass stc-b (stc-a) ())
(defclass stc-c (stc-b) ())
(defclass stc-d () ())
(defclass stc-m (stc-b stc-d) ())
(defstruct stc-s)
(defstruct (stc-t (:include stc-s)))
(define-condition stc-e (error) ())

(defun stc-sub (x y) (multiple-value-list (subtypep x y)))
(defun stc-pairs () (dotcl::%clos-counter 7))
(defun stc-many (x y n) (let ((r nil)) (dotimes (i n r) (setq r (subtypep x y)))))

(deftest-emitting-only subtypep-class-names.takes-the-class-path
  (progn (stc-many 'stc-c 'stc-a 3)
         (let ((before (stc-pairs)))
           (stc-many 'stc-c 'stc-a 1000) (stc-many 'stc-a 'stc-c 1000)
           (- (stc-pairs) before)))
  2000)

(deftest subtypep-class-names.values
  (list (stc-sub 'stc-c 'stc-a) (stc-sub 'stc-a 'stc-c) (stc-sub 'stc-a 'stc-a) (stc-sub 'stc-b 'stc-d)
        (stc-sub 'stc-m 'stc-a) (stc-sub 'stc-m 'stc-d) (stc-sub 'stc-d 'stc-m)
        (stc-sub 'stc-t 'stc-s) (stc-sub 'stc-s 'stc-t) (stc-sub 'stc-e 'error)
        (stc-sub 'stc-c 't) (stc-sub 'stc-c 'standard-object) (stc-sub 'stc-c 'nil)
        (stc-sub 'stc-c 'stc-no-such-class) (stc-sub 'stc-no-such-class 'stc-a)
        (stc-sub 'stc-c '(or stc-a integer)) (stc-sub 'stc-c '(and stc-a (not stc-d))))
  ((t t) (nil t) (t t) (nil t) (t t) (t t) (nil t) (t t) (nil t) (t t) (t t) (t t) (nil t)
   (nil nil) (nil nil) (t t) (nil nil)))

(defclass stc-r1 () ())
(defclass stc-r2 () ())

(deftest subtypep-class-names.follows-redefinition
  (progn
    (stc-many 'stc-r2 'stc-r1 5)
    (let ((before (stc-sub 'stc-r2 'stc-r1)))
      (defclass stc-r2 (stc-r1) ())
      (let ((after (stc-sub 'stc-r2 'stc-r1)))
        (defclass stc-r2 () ())
        (list before after (stc-sub 'stc-r2 'stc-r1)))))
  ((nil t) (t t) (nil t)))

(deftest subtypep-class-names.deftype-and-class-removal
  (progn
    (deftype stc-alias () 'stc-a)
    (let ((alias (list (stc-sub 'stc-alias 'stc-a) (stc-sub 'stc-c 'stc-alias))))
      (setf (find-class 'stc-temp) (find-class 'stc-c))
      (list alias (stc-sub 'stc-temp 'stc-a))))
  (((t t) (t t)) (t t)))
