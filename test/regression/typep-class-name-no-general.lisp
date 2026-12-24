;;; (TYPEP x 'class-name) for an ordinary CLOS class answers a "no" from the instance's class
;;; precedence list, and from the kind of object for a plain object or a built-in stream, without
;;; the general interpretation of the specifier. The counter reads how often that ran.

(defclass %tcn-a () ())
(defclass %tcn-b (%tcn-a) ())
(defclass %tcn-c (%tcn-a) ())
(defclass %tcn-d (%tcn-b %tcn-c) ())
(defclass %tcn-other () ())

(defun %tcn-general () (dotnet:static "DotCL.Runtime" "TypepGeneralCallCount"))
(defmacro %tcn-general-delta (&body body)
  `(let ((g0 (%tcn-general))) ,@body (- (%tcn-general) g0)))

(defun %tcn-run (n x type)
  (dotimes (i n) (typep x type)))

(deftest typep-class-name.answers
  (let ((b (make-instance '%tcn-b)) (d (make-instance '%tcn-d)) (o (make-instance '%tcn-other)))
    (list (typep b '%tcn-a) (typep b '%tcn-b) (typep b '%tcn-c) (typep b '%tcn-other)
          (typep d '%tcn-a) (typep d '%tcn-b) (typep d '%tcn-c) (typep d '%tcn-d)
          (typep o '%tcn-a) (typep o '%tcn-other)))
  (t t nil nil t t t t nil t))

(deftest typep-class-name.plain-objects-and-streams
  (let ((s (make-string-output-stream)))
    (list (typep 5 '%tcn-a) (typep "x" '%tcn-a) (typep 'sym '%tcn-a) (typep '(1) '%tcn-a)
          (typep nil '%tcn-a) (typep 1.5d0 '%tcn-a) (typep #(1) '%tcn-a) (typep s '%tcn-a)
          (typep *standard-output* '%tcn-a)))
  (nil nil nil nil nil nil nil nil nil))

(deftest typep-class-name.a-no-does-not-run-the-general-typep
  (let* ((o (make-instance '%tcn-other)) (s (make-string-output-stream))
         (d-inst (%tcn-general-delta (%tcn-run 50 o '%tcn-a)))
         (d-int (%tcn-general-delta (%tcn-run 50 5 '%tcn-a)))
         (d-str (%tcn-general-delta (%tcn-run 50 s '%tcn-a)))
         (d-yes (%tcn-general-delta (%tcn-run 50 (make-instance '%tcn-b) '%tcn-a))))
    (list d-inst d-int d-str d-yes))
  (0 0 0 0))

(deftest typep-class-name.redefinition
  (progn
    (defclass %tcn-r1 () ())
    (defclass %tcn-r2 (%tcn-r1) ())
    (let ((i (make-instance '%tcn-r2)) (before nil) (after nil) (fresh nil))
      (setq before (typep i '%tcn-r1))
      (defclass %tcn-r2 () ())
      (setq after (typep i '%tcn-r1))
      (setq fresh (typep (make-instance '%tcn-r2) '%tcn-r1))
      (list before after fresh)))
  (t nil nil))

(deftest typep-class-name.redefinition-adds-a-superclass
  (progn
    (defclass %tcn-s1 () ())
    (defclass %tcn-s2 () ())
    (let ((i (make-instance '%tcn-s2)) (before nil) (after nil))
      (setq before (typep i '%tcn-s1))
      (defclass %tcn-s2 (%tcn-s1) ())
      (setq after (typep (make-instance '%tcn-s2) '%tcn-s1))
      (list before after)))
  (nil t))

(deftest typep-class-name.change-class
  (let ((i (make-instance '%tcn-b)))
    (let ((was (list (typep i '%tcn-b) (typep i '%tcn-other))))
      (change-class i '%tcn-other)
      (append was (list (typep i '%tcn-b) (typep i '%tcn-other)))))
  (t nil nil t))

(deftest typep-class-name.condition-and-structure-classes
  (progn
    (define-condition %tcn-cond (error) ())
    (defstruct %tcn-st1 x)
    (defstruct (%tcn-st2 (:include %tcn-st1)) y)
    (list (typep (make-condition '%tcn-cond) '%tcn-cond) (typep (make-condition '%tcn-cond) 'error)
          (typep (make-condition '%tcn-cond) '%tcn-a)
          (typep (make-%tcn-st2) '%tcn-st1) (typep (make-%tcn-st1) '%tcn-st2)
          (typep (make-%tcn-st1) '%tcn-a) (typep (make-instance '%tcn-a) '%tcn-st1)))
  (t t nil t nil nil nil))

(deftest typep-class-name.built-in-class-names
  (list (typep 5 'integer) (typep (make-instance '%tcn-a) 'standard-object) (typep (make-instance '%tcn-a) 't)
        (typep 5 'standard-object) (typep (make-instance '%tcn-a) 'integer))
  (t t t nil nil))
