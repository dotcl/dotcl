;;; A dimension an earlier init changes is read where the MAKE-ARRAY is.

(deftest make-array-dim-assigned-before.local-function
  (let ((d 3))
    (flet ((g () (setq d 5) 0))
      (let ((x (g))
            (a (make-array d :element-type 'fixnum :initial-element 0)))
        (list x (length a)))))
  (0 5))

(deftest make-array-dim-assigned-before.setq
  (let ((d 3))
    (let ((x (setq d 5))
          (a (make-array d :element-type 'fixnum :initial-element 0)))
      (list x (length a))))
  (5 5))

(deftest make-array-dim-assigned-before.two-arrays
  (flet ((f (d)
           (let ((a (make-array d :element-type 'fixnum :initial-element 1))
                 (b (make-array d :element-type 'fixnum :initial-element 2)))
             (list (length a) (+ (aref a 0) (aref b 0))))))
    (f 4))
  (4 3))
