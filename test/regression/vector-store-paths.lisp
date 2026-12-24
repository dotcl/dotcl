;;; Stores into the element array of a general vector (SETF AREF, VECTOR-PUSH, REPLACE, FILL, MAP, SORT) go through
;;; one array-type check instead of one per element; the answers, and the errors of a store out of bounds, are
;;; SBCL's. The expected text is SBCL's answer.

(defun vsp-suite ()
  (let ((r '()))
    (flet ((add (x) (push x r)))
      (let ((v (make-array 5 :initial-contents '(5 3 1 4 2))))
        (add (list (sort (copy-seq v) #'<) (stable-sort (copy-seq v) #'>) (sort (copy-seq v) #'< :key #'-)
                   (map 'simple-vector #'1+ v) (map 'vector (lambda (x y) (+ x y)) v v)
                   (replace (make-array 5 :initial-element 0) v :start1 1 :end2 3) (fill (copy-seq v) 9 :start 1 :end 3))))
      (let ((v (make-array 3 :adjustable t :fill-pointer 0)))
        (add (list (vector-push 1 v) (vector-push 2 v) (vector-push 3 v) (vector-push 4 v) (copy-seq v)
                   (vector-push-extend 5 v) (vector-push-extend 6 v 1) (length v) (aref v 4))))
      (let ((v (make-array 4 :initial-element 0)))
        (add (list (handler-case (setf (aref v 4) 1) (error () :oob)) (handler-case (setf (aref v -1) 1) (error () :neg))
                   (handler-case (setf (svref v 9) 1) (error () :svref-oob)) (setf (aref v 3) 7) v)))
      (let* ((base (make-array 6 :initial-contents '(0 1 2 3 4 5))) (d (make-array 3 :displaced-to base :displaced-index-offset 2)))
        (add (list (progn (setf (aref d 1) :x) base) (replace d '(a b c)) base (sort (copy-seq d) #'string<))))
      (let ((s (make-array 4 :element-type 'fixnum :initial-contents '(4 2 3 1))))
        (add (list (sort s #'<) (map 'vector #'1+ s) (replace (make-array 6 :initial-element 0) s :start1 1))))
      (add (list (sort (vector "b" "a" "c") #'string<) (sort (list 3 1 2) #'<) (sort (copy-seq "cab") #'char<)
                 (stable-sort (vector '(1 . a) '(0 . b) '(1 . c) '(0 . d)) #'< :key #'car))))
    (nreverse r)))

(deftest vector-store-paths.same-answers-as-sbcl
  (let ((*print-pretty* nil)) (prin1-to-string (vsp-suite)))
  "((#(1 2 3 4 5) #(5 4 3 2 1) #(5 4 3 2 1) #(6 4 2 5 3) #(10 6 2 8 4) #(0 5 3 1 0) #(5 9 9 4 2)) (0 1 2 NIL #(1 2 3) 3 4 5 6) (:OOB :NEG :SVREF-OOB 7 #(0 0 0 7)) (#(0 1 A B C 5) #(A B C) #(0 1 A B C 5) #(A B C)) (#(1 2 3 4) #(2 3 4 5) #(0 1 2 3 4 0)) (#(\"a\" \"b\" \"c\") (1 2 3) \"abc\" #((0 . B) (0 . D) (1 . A) (1 . C))))")
