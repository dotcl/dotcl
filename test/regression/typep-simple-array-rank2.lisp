;;; (simple-array ELEMENT (* *)), (simple-array ELEMENT 2) and the rank 3 forms are tested from the rank,
;;; the dimensions and the element type kept per stored type, not by the general TYPEP. A function with a
;;; declared rank 2 array parameter checked it at every call for about 90 ns and 90 bytes.

(deftest typep-simple-array-rank2.answers
  (let ((d2 (make-array '(2 3) :element-type 'double-float :initial-element 0d0))
        (f2 (make-array '(2 3) :element-type 'fixnum :initial-element 0))
        (t2 (make-array '(2 3) :initial-element 0))
        (d3 (make-array '(2 3 4) :element-type 'double-float :initial-element 0d0))
        (v1 (make-array 6 :element-type 'double-float :initial-element 0d0))
        (adj (make-array '(2 3) :adjustable t :initial-element 0))
        (disp (make-array '(2 3) :displaced-to (make-array 6 :initial-element 0))))
    (list (typep d2 '(simple-array double-float (* *))) (typep d2 '(simple-array double-float 2))
          (typep d2 '(simple-array double-float (2 3))) (typep d2 '(simple-array double-float (3 2)))
          (typep d2 '(simple-array double-float (2 *))) (typep d2 '(simple-array * (* *)))
          (typep d2 '(simple-array fixnum (* *))) (typep f2 '(simple-array fixnum (* *)))
          (typep f2 '(simple-array double-float (* *))) (typep t2 '(simple-array t (* *)))
          (typep t2 '(simple-array fixnum (* *))) (typep d3 '(simple-array double-float (* * *)))
          (typep d3 '(simple-array double-float (* *))) (typep d3 '(simple-array double-float 3))
          (typep v1 '(simple-array double-float (* *))) (typep adj '(simple-array t (* *)))
          (typep disp '(simple-array t (* *))) (typep "ab" '(simple-array character (* *)))
          (typep nil '(simple-array t (* *))) (typep 5 '(simple-array t 2))))
  (t t t nil t t nil t nil t nil t nil t nil nil nil nil nil nil))

(deftype rank2-elt () 'fixnum)
(deftest typep-simple-array-rank2.deftype-redefined
  (let ((f2 (make-array '(2 2) :element-type 'fixnum :initial-element 0))
        (d2 (make-array '(2 2) :element-type 'double-float :initial-element 0d0)))
    (let ((a (list (typep f2 '(simple-array rank2-elt (* *))) (typep d2 '(simple-array rank2-elt (* *))))))
      (eval '(deftype rank2-elt () 'double-float))
      (let ((b (list (typep f2 '(simple-array rank2-elt (* *))) (typep d2 '(simple-array rank2-elt (* *))))))
        (eval '(deftype rank2-elt () 'fixnum))
        (list a b))))
  ((t nil) (nil t)))

(defun sar2-check (a) (declare (type (simple-array fixnum (* *)) a)) 1)
(defun sar2-id (a) (declare (ignore a)) 1)

(defun sar2-bytes (fn a)
  (let ((s 0))
    (declare (fixnum s))
    (dotimes (i 2000) (setq s (logand (+ s (the fixnum (funcall fn a))) 255)))
    (/ (min-allocated-bytes-logged
        (lambda ()
          (let ((s 0))
            (declare (fixnum s))
            (dotimes (i 20000) (setq s (logand (+ s (the fixnum (funcall fn a))) 255)))
            s)))
       20000.0)))

;;; Checking a declared rank 2 argument allocates nothing (before: 88 bytes a call).
(deftest-compiled-only typep-simple-array-rank2.declared-argument-allocates-nothing
  (let ((a (make-array '(2 2) :element-type 'fixnum :initial-element 0)))
    (< (- (sar2-bytes #'sar2-check a) (sar2-bytes #'sar2-id a)) 8))
  t)
