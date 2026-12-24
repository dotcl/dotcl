;;; Declaimed special variables: the forms whose value is known to satisfy the proclaimed type
;;; (a rebinding or store of the variable to itself, a one-dimensional MAKE-ARRAY of the declared
;;; element type) are not checked, and every other form still is.

(defvar *dfp-fa* (make-array 0 :element-type 'fixnum))
(declaim (type (array fixnum (*)) *dfp-fa*))
(defvar *dfp-vf* (make-array 0 :element-type 'fixnum))
(declaim (type (vector fixnum) *dfp-vf*))
(defvar *dfp-sv* (vector 1))
(declaim (type simple-vector *dfp-sv*))
(defvar *dfp-sd* (make-array 1 :element-type 'double-float))
(declaim (type (simple-array double-float (*)) *dfp-sd*))
(defvar *dfp-vt* (make-array 0 :adjustable t :fill-pointer 0))
(declaim (type (vector t) *dfp-vt*))
(defvar *dfp-ch* (make-string 1))
(declaim (type (array character (*)) *dfp-ch*))

(defun %dfp-outcome (fn &rest args)
  (handler-case (list :ok (apply fn args))
    (type-error () (list :type-error))))

;; the variable bound or stored to itself
(defun %dfp-self-let () (let ((*dfp-fa* *dfp-fa*)) (typep *dfp-fa* '(array fixnum (*)))))
(defun %dfp-self-let* () (let* ((a 1) (*dfp-sv* *dfp-sv*)) (list a (typep *dfp-sv* 'simple-vector))))
(defun %dfp-self-setq () (let ((*dfp-sd* *dfp-sd*)) (setq *dfp-sd* *dfp-sd*) (typep *dfp-sd* '(simple-array double-float (*)))))
(defun %dfp-self-setf () (let ((*dfp-vf* *dfp-vf*)) (setf *dfp-vf* *dfp-vf*) (typep *dfp-vf* '(vector fixnum))))

(deftest declaimed-special-fastpath.self
  (list (%dfp-outcome #'%dfp-self-let) (%dfp-outcome #'%dfp-self-let*)
        (%dfp-outcome #'%dfp-self-setq) (%dfp-outcome #'%dfp-self-setf))
  ((:ok t) (:ok (1 t)) (:ok t) (:ok t)))

;; MAKE-ARRAY forms that satisfy the declaration (checked or not, the value has the declared type)
(defun %dfp-fa-lit () (setq *dfp-fa* (make-array 3 :element-type 'fixnum :initial-element 7)) (list (length *dfp-fa*) (aref *dfp-fa* 2)))
(defun %dfp-fa-n (n) (setq *dfp-fa* (make-array n :element-type 'fixnum)) (length *dfp-fa*))
(defun %dfp-fa-fix (n) (declare (fixnum n)) (let ((*dfp-fa* (make-array n :element-type 'fixnum :initial-element 0))) (length *dfp-fa*)))
(defun %dfp-vf () (setq *dfp-vf* (make-array 4 :element-type 'fixnum)) (typep *dfp-vf* '(vector fixnum)))
(defun %dfp-sv () (setq *dfp-sv* (make-array 5 :initial-element 0)) (typep *dfp-sv* 'simple-vector))
(defun %dfp-sd () (setq *dfp-sd* (make-array 2 :element-type 'double-float :initial-element 1d0)) (typep *dfp-sd* '(simple-array double-float (*))))
(defun %dfp-sv-contents () (setq *dfp-sv* (make-array 3 :initial-contents '(a b c))) (aref *dfp-sv* 2))

(deftest declaimed-special-fastpath.make-array-ok
  (list (%dfp-outcome #'%dfp-fa-lit) (%dfp-outcome #'%dfp-fa-n 6) (%dfp-outcome #'%dfp-fa-fix 2)
        (%dfp-outcome #'%dfp-vf) (%dfp-outcome #'%dfp-sv) (%dfp-outcome #'%dfp-sd)
        (%dfp-outcome #'%dfp-sv-contents))
  ((:ok (3 7)) (:ok 6) (:ok 2) (:ok t) (:ok t) (:ok t) (:ok c)))

;; forms that do not satisfy it, and the forms the fast path must not take for ones that do
(defun %dfp-fa-dims (d) (setq *dfp-fa* (make-array d :element-type 'fixnum)) 1)
(defun %dfp-fa-double () (setq *dfp-fa* (make-array 3 :element-type 'double-float)) 1)
(defun %dfp-fa-t () (setq *dfp-fa* (make-array 3)) 1)
(defun %dfp-sv-fixnum () (setq *dfp-sv* (make-array 3 :element-type 'fixnum)) 1)
(defun %dfp-sv-fill () (setq *dfp-sv* (make-array 3 :fill-pointer 0)) 1)
(defun %dfp-sv-adjustable () (setq *dfp-sv* (make-array 3 :adjustable t)) 1)
(defun %dfp-sd-fill () (setq *dfp-sd* (make-array 3 :element-type 'double-float :fill-pointer 0)) 1)
(defun %dfp-sd-single () (setq *dfp-sd* (make-array 3 :element-type 'single-float)) 1)
(defun %dfp-vt-fill () (setq *dfp-vt* (make-array 3 :fill-pointer 0)) (fill-pointer *dfp-vt*))
(defun %dfp-vt-adj () (setq *dfp-vt* (make-array 3 :adjustable t)) (adjustable-array-p *dfp-vt*))
(defun %dfp-fa-fill () (setq *dfp-fa* (make-array 3 :element-type 'fixnum :fill-pointer 1)) (fill-pointer *dfp-fa*))
(defun %dfp-fa-bad-init () (setq *dfp-fa* (make-array 3 :element-type 'fixnum :initial-element "a")) 1)
(defun %dfp-fa-neg () (setq *dfp-fa* (make-array -1 :element-type 'fixnum)) 1)
(defun %dfp-fa-et (et) (setq *dfp-fa* (make-array 3 :element-type et)) 1)
(defun %dfp-let-dims (d) (let ((*dfp-sv* (make-array d))) 1))

(deftest declaimed-special-fastpath.make-array-wrong
  (list (%dfp-outcome #'%dfp-fa-dims '(2 2)) (%dfp-outcome #'%dfp-fa-dims 2)
        (%dfp-outcome #'%dfp-fa-double) (%dfp-outcome #'%dfp-fa-t) (%dfp-outcome #'%dfp-sv-fixnum)
        (%dfp-outcome #'%dfp-sv-fill) (%dfp-outcome #'%dfp-sv-adjustable)
        (%dfp-outcome #'%dfp-sd-fill) (%dfp-outcome #'%dfp-sd-single)
        (%dfp-outcome #'%dfp-let-dims '(2 2)) (%dfp-outcome #'%dfp-let-dims 3)
        (%dfp-outcome #'%dfp-fa-et 'double-float) (%dfp-outcome #'%dfp-fa-et 'fixnum))
  ((:type-error) (:ok 1) (:type-error) (:type-error) (:type-error)
   (:type-error) (:type-error) (:type-error) (:type-error)
   (:type-error) (:ok 1) (:type-error) (:ok 1)))

(deftest declaimed-special-fastpath.make-array-options
  (list (%dfp-outcome #'%dfp-vt-fill) (%dfp-outcome #'%dfp-vt-adj) (%dfp-outcome #'%dfp-fa-fill)
        (%dfp-outcome #'%dfp-fa-bad-init))
  ((:ok 0) (:ok t) (:ok 1) (:type-error)))

;; element type upgrading: the declaration is satisfied exactly when TYPEP says so
(defun %dfp-ch-base () (setq *dfp-ch* (make-array 3 :element-type 'base-char :initial-element #\a)) 1)
(defun %dfp-ch-char () (setq *dfp-ch* (make-array 3 :element-type 'character :initial-element #\a)) 1)

(deftest declaimed-special-fastpath.upgrade
  (list (equal (%dfp-outcome #'%dfp-ch-base)
               (if (typep (make-array 3 :element-type 'base-char :initial-element #\a) '(array character (*)))
                   '(:ok 1) '(:type-error)))
        (%dfp-outcome #'%dfp-ch-char))
  (t (:ok 1)))

(deftest declaimed-special-fastpath.unsafe-nil
  (%dfp-outcome #'%dfp-fa-neg)
  (:type-error))
