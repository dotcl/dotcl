;;; ROW-MAJOR-AREF and (SETF ROW-MAJOR-AREF) are direct runtime calls, not a call of the registered
;;; function with an argument array and a boxed subscript (40 bytes and a call through the function
;;; object for every element of a rank 2 or rank 3 array).

(defun rmd-ref (a i) (declare (type (simple-array fixnum (* *)) a) (fixnum i)) (row-major-aref a i))
(defun rmd-ref-any (a i) (row-major-aref a i))
(defun rmd-set (a i v) (setf (row-major-aref a i) v))

(deftest row-major-aref-direct.values
  (let ((a2 (make-array '(2 3) :initial-contents '((1 2 3) (4 5 6))))
        (d3 (make-array '(2 2 2) :element-type 'double-float :initial-contents '(((1d0 2d0) (3d0 4d0)) ((5d0 6d0) (7d0 8d0)))))
        (f2 (make-array '(2 2) :element-type 'fixnum :initial-contents '((10 20) (30 40))))
        (s (make-string 3 :initial-element #\a))
        (disp (make-array '(2 2) :displaced-to (make-array 4 :initial-contents '(a b c d)))))
    (list (loop for i below 6 collect (rmd-ref-any a2 i))
          (loop for i below 8 collect (rmd-ref-any d3 i))
          (loop for i below 4 collect (rmd-ref f2 i))
          (rmd-ref-any s 2)
          (loop for i below 4 collect (rmd-ref-any disp i))
          (rmd-ref-any (make-array 3 :element-type 'bit :initial-contents '(1 0 1)) 2)
          (let ((fp (make-array 5 :fill-pointer 2 :initial-element 7))) (rmd-ref-any fp 4))))
  ((1 2 3 4 5 6) (1d0 2d0 3d0 4d0 5d0 6d0 7d0 8d0) (10 20 30 40) #\a (a b c d) 1 7))

(deftest row-major-aref-direct.errors
  (let ((a (make-array '(2 2) :initial-element 0)))
    (list (handler-case (rmd-ref-any a 4) (error () :index-error))
          (handler-case (rmd-ref-any a -1) (error () :index-error))
          (handler-case (rmd-ref-any a 1.5) (error () :type-error))
          (handler-case (rmd-ref-any a (expt 10 30)) (error () :bignum-error))
          (handler-case (rmd-ref-any '(1 2) 0) (error () :not-array))
          (handler-case (rmd-set a 9 1) (error () :index-error))))
  (:index-error :index-error :type-error :bignum-error :not-array :index-error))

(deftest row-major-aref-direct.setf
  (let ((a (make-array '(2 3) :initial-element 0)) (s (make-string 2 :initial-element #\a)))
    (rmd-set a 4 'x) (rmd-set s 1 #\z)
    (list (aref a 1 1) (row-major-aref a 4) s (handler-case (rmd-set s 0 5) (error () :not-char))))
  (x x "az" :not-char))

(defun rmd-id (a i) (declare (ignore a) (fixnum i)) i)
(defun rmd-bytes (fn a)
  (let ((s 0))
    (declare (fixnum s))
    (dotimes (i 2000) (setq s (logand (+ s (the fixnum (funcall fn a 3))) 255)))
    (/ (min-allocated-bytes-logged
        (lambda ()
          (let ((s 0))
            (declare (fixnum s))
            (dotimes (i 20000) (setq s (logand (+ s (the fixnum (funcall fn a 3))) 255)))
            s)))
       20000.0)))

;;; A typed fixnum element is read with no allocation of its own: the same loop over a function that returns
;;; its subscript allocates as much (before: 40 bytes more a call).
(deftest-compiled-only row-major-aref-direct.no-allocation
  (let ((a (make-array '(2 2) :element-type 'fixnum :initial-contents '((1 2) (3 4)))))
    (< (- (rmd-bytes #'rmd-ref a) (rmd-bytes #'rmd-id a)) 8))
  t)
