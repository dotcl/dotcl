;;; INCF / DECF of an AREF whose array and index are plain variables: the
;;; variables are used directly instead of through temporaries, so a typed array
;;; element update stays on the raw path. The result and the order in which the
;;; place and the delta are evaluated must not change.

(defun %iapt-dbl (wg in k g)
  (declare (type (simple-array double-float (*)) wg in) (type fixnum k) (type double-float g))
  (incf (aref wg k) (* (aref in k) g))
  (decf (aref wg (1+ k)) (* 2d0 g))
  (aref wg k))

(defun %iapt-fix (a i)
  (declare (type (simple-array fixnum (*)) a) (type fixnum i))
  (list (incf (aref a i) 5) (decf (aref a i) 2) (incf (aref a 0)) (aref a i)))

(defun %iapt-order (a i)
  ;; the delta assigns I: the place was fixed before the delta ran
  (incf (aref a i) (progn (setq i 1) 10))
  (list (aref a 0) (aref a 1) i))

(defun %iapt-order-index-call (a)
  (let ((trace '()))
    (flet ((idx () (push :idx trace) 0)
           (delta () (push :delta trace) 7))
      (incf (aref a (idx)) (delta)))
    (list (reverse trace) (aref a 0))))

(defun %iapt-closure (a)
  (let* ((i 0) (bump (lambda () (setq i 1) 5)))
    (incf (aref a i) (funcall bump))
    (list (aref a 0) (aref a 1) i)))

(defun %iapt-general (v i)
  (incf (aref v i) 1.5)
  (decf (aref v i) 1/2)
  (aref v i))

(deftest incf-aref-plain-temps.double-array
  (let ((wg (make-array 4 :element-type 'double-float :initial-element 1d0))
        (in (make-array 4 :element-type 'double-float :initial-element 0.5d0)))
    (list (%iapt-dbl wg in 0 0.25d0) (coerce wg 'list)))
  (1.125d0 (1.125d0 0.5d0 1d0 1d0)))

(deftest incf-aref-plain-temps.fixnum-array
  (%iapt-fix (make-array 3 :element-type 'fixnum :initial-element 10) 1)
  (15 13 11 13))

(deftest incf-aref-plain-temps.delta-assigns-index
  (%iapt-order (make-array 2 :initial-element 0) 0)
  (10 0 1))

(deftest incf-aref-plain-temps.evaluation-order-with-calls
  (%iapt-order-index-call (make-array 1 :initial-element 0))
  ((:idx :delta) 7))

(deftest incf-aref-plain-temps.closure-assigns-index
  (%iapt-closure (make-array 2 :initial-element 0))
  (5 0 1))

(deftest incf-aref-plain-temps.untyped-vector
  (%iapt-general (make-array 2 :initial-element 1) 1)
  2.0)

(deftest incf-aref-plain-temps.value-of-form
  (let ((v (make-array 2 :initial-element 3)) (i 1))
    (list (incf (aref v i)) (decf (aref v i) 10) (incf (aref v 0) i)))
  (4 -6 4))

;;; Symbol macros: their expansion is evaluated at every use, so a symbol macro as the
;;; array, the index or inside the delta must not be read again after the delta.
(defvar *iapt-calls* 0)
(defvar *iapt-array* (make-array 3 :initial-element 0))
(defun %iapt-get-array () (incf *iapt-calls*) *iapt-array*)

(deftest incf-aref-plain-temps.symbol-macro-array-evaluated-once
  (progn
    (setq *iapt-calls* 0 *iapt-array* (make-array 3 :initial-element 0))
    (symbol-macrolet ((arr (%iapt-get-array)))
      (let ((i 1)) (incf (aref arr i) 5) (decf (aref arr i) 2)))
    (list *iapt-calls* (aref *iapt-array* 1)))
  (2 3))

(deftest incf-aref-plain-temps.symbol-macro-index-evaluated-once
  (let ((a (make-array 3 :initial-element 0)) (n 0))
    (symbol-macrolet ((i (progn (incf n) 1)))
      (incf (aref a i) 7))
    (list n (coerce a 'list)))
  (1 (0 7 0)))

(deftest incf-aref-plain-temps.symbol-macro-delta-assigns
  (let ((a (make-array 5 :initial-element 0)) (i 1))
    (symbol-macrolet ((d (progn (setq i 3) 10)))
      (incf (aref a i) d))
    (list i (coerce a 'list)))
  (3 (0 10 0 0 0)))

(defvar *iapt-special-array* (make-array 2 :initial-element 1))
(deftest incf-aref-plain-temps.special-variable-array
  (progn (incf (aref *iapt-special-array* 1) 4) (decf (aref *iapt-special-array* 0) 1)
         (coerce *iapt-special-array* 'list))
  (0 5))

(deftest incf-aref-plain-temps.two-dimensional
  (let ((m (make-array '(2 2) :initial-element 1)) (i 1) (j 0))
    (incf (aref m i j) 3) (decf (aref m j i) 1)
    (list (aref m 1 0) (aref m 0 1) (aref m 0 0)))
  (4 0 1))

;;; Cases from the audit: a symbol macro that counts evaluations, as the index or in the delta.
(deftest incf-aref-plain-temps.audit-index-symbol-macro
  (let ((a (vector 0 0 0)) (n 0))
    (symbol-macrolet ((i (incf n)))
      (incf (aref a i) 10)
      (list (coerce a 'list) n)))
  ((0 10 0) 1))

(deftest incf-aref-plain-temps.audit-index-also-in-delta
  (let ((a (vector 0 0 0)) (n 0))
    (symbol-macrolet ((i (incf n)))
      (incf (aref a i) (aref a i))
      (list (coerce a 'list) n)))
  ((0 0 0) 2))

(deftest incf-aref-plain-temps.audit-double-array-index-symbol-macro
  (let ((a (make-array 3 :element-type 'double-float :initial-element 1d0)) (n 0))
    (symbol-macrolet ((i (incf n)))
      (incf (aref a i) 1d0)
      (list (coerce a 'list) n)))
  ((1d0 2d0 1d0) 1))

(deftest incf-aref-plain-temps.audit-delta-symbol-macro-counts
  (let ((a (vector 0 0 0)) (n 0))
    (symbol-macrolet ((j (incf n 10)))
      (decf (aref a 2) j)
      (list (coerce a 'list) n)))
  ((0 0 -10) 10))
