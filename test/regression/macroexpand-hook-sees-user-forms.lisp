;; DEFCLASS and DEFINE-CONDITION expand into forms that define the accessor methods and the class. A program that watches
;; *MACROEXPAND-HOOK* (a documentation parser) must see the macro calls the user wrote, not these: the hook is called
;; for DEFCLASS / DEFINE-CONDITION once and for no DEFMETHOD or DEFCLASS inside them. The classes still work.

(defun %mhs-heads (form)
  (let ((seen '()))
    (let ((*macroexpand-hook*
            (lambda (function form env)
              (when (consp form) (push (symbol-name (car form)) seen))
              (funcall function form env))))
      (eval form))
    (nreverse seen)))

(deftest-compiled-only macroexpand-hook-sees-user-forms.defclass
  (let ((heads (%mhs-heads '(defclass %mhs-c ()
                              ((a :accessor %mhs-a :initarg :a)
                               (b :reader %mhs-b :initarg :b)
                               (c :writer %mhs-set-c))))))
    (list (count "DEFCLASS" heads :test #'string=)
          (count "DEFMETHOD" heads :test #'string=)))
  (1 0))

(deftest-compiled-only macroexpand-hook-sees-user-forms.define-condition
  (let ((heads (%mhs-heads '(define-condition %mhs-cond (error)
                              ((x :initarg :x :reader %mhs-x))
                              (:report (lambda (c s) (format s "x=~A" (%mhs-x c))))))))
    (list (count "DEFINE-CONDITION" heads :test #'string=)
          (count "DEFCLASS" heads :test #'string=)))
  (1 0))

(deftest-compiled-only macroexpand-hook-sees-user-forms.written-methods-are-seen
  (let ((heads (%mhs-heads '(defmethod %mhs-written ((x integer)) x))))
    (count "DEFMETHOD" heads :test #'string=))
  1)

;; Defined here, not by the tests above, which are not run in every evaluator mode.
(deftest macroexpand-hook-sees-user-forms.still-works
  (progn
    (eval '(defclass %mhs-d ()
             ((a :accessor %mhs-da :initarg :a)
              (b :reader %mhs-db :initarg :b)
              (c :writer %mhs-set-dc))))
    (eval '(define-condition %mhs-dcond (error)
             ((x :initarg :x :reader %mhs-dx))
             (:report (lambda (c s) (format s "x=~A" (%mhs-dx c))))))
    (let ((o (make-instance '%mhs-d :a 1 :b 2)))
      (setf (%mhs-da o) 10)
      (%mhs-set-dc 7 o)
      (list (%mhs-da o) (%mhs-db o) (slot-value o 'c)
            (handler-case (error '%mhs-dcond :x 5) (%mhs-dcond (e) (princ-to-string e))))))
  (10 2 7 "x=5"))
