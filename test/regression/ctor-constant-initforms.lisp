;;; MAKE-INSTANCE with constant initargs fills the literal initforms and lets the initargs overwrite them,
;;; for few slots and for many.

(defclass %cci-few () ((a :initarg :a :initform 1) (b :initform 2) (c :initarg :c) (d)))

(defclass %cci-many ()
  ((s0 :initarg :s0 :initform 0) (s1 :initform 1) (s2 :initform 2) (s3 :initform 3) (s4 :initform 4)
   (s5 :initform 5) (s6 :initform 6) (s7 :initform 7) (s8 :initform 8) (s9 :initform 9) (s10)
   (s11 :initform 11) (s12 :initform 12) (s13 :initform 13) (s14 :initform 14) (s15 :initform 15)
   (s16 :initform 16) (s17 :initform 17) (s18 :initarg :s18 :initform 18)))

(defun %cci-values (object names)
  (mapcar (lambda (n) (if (slot-boundp object n) (slot-value object n) :unbound)) names))

(deftest ctor-constant-initforms.few
  (let (r)
    (dotimes (i 3 r)
      (setq r (list (%cci-values (make-instance '%cci-few :c 30) '(a b c d))
                    (%cci-values (make-instance '%cci-few :a 10 :a 11) '(a b c d))))))
  ((1 2 30 :unbound) (10 2 :unbound :unbound)))

(deftest ctor-constant-initforms.many
  (let (r)
    (dotimes (i 3 r)
      (setq r (%cci-values (make-instance '%cci-many :s18 180) '(s0 s1 s9 s10 s11 s16 s17 s18)))))
  (0 1 9 :unbound 11 16 17 180))
