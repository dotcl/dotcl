;;; Closures that only forward their &REST list (alexandria's COMPOSE, CURRY, RCURRY, (lambda (&rest r) (apply f x r))) are called with
;;; up to four arguments without the argument array of the &REST entry: no allocation per call, the same values, the
;;; same errors, five or more arguments through the ordinary entry, and a closure that uses its &REST list for anything
;;; else is not touched.

(declaim (notinline %rf-list %rf-mv %rf-sum))
(defun %rf-list (&rest args) args)
(defun %rf-mv (&rest args) (values-list (reverse args)))
(defun %rf-sum (&rest args) (apply #'+ args))

(defun %rf-apply (f) (lambda (&rest r) (apply f r)))
(defun %rf-apply1 (f x) (lambda (&rest r) (apply f x r)))
(defun %rf-apply2 (f x y) (lambda (&rest r) (declare (dynamic-extent r)) (apply f x y r)))
(defun %rf-compose (f g) (lambda (&rest r) (funcall f (apply g r))))
(defun %rf-curry (f &rest a) (lambda (&rest more) (multiple-value-call f (values-list a) (values-list more))))
(defun %rf-rcurry (f &rest a) (lambda (&rest more) (multiple-value-call f (values-list more) (values-list a))))
(defun %rf-uses-rest (f) (lambda (&rest r) (list (apply f r) r)))
(defun %rf-assigned (f) (let ((g f)) (prog1 (lambda (&rest r) (apply g r)) (setq g #'%rf-list))))

(defun %rf-calls (fn) (loop for n from 0 to 6 collect (apply fn (loop for i below n collect i))))

(deftest rest-forwarder.apply-forms
  (list (%rf-calls (%rf-apply #'%rf-list))
        (%rf-calls (%rf-apply1 #'%rf-list :x))
        (%rf-calls (%rf-apply2 #'%rf-list :x :y))
        (funcall (%rf-apply #'%rf-sum) 1 2 3) (funcall (%rf-apply1 #'%rf-sum 10) 1 2)
        (multiple-value-list (funcall (%rf-apply #'%rf-mv) 1 2 3)))
  ((nil (0) (0 1) (0 1 2) (0 1 2 3) (0 1 2 3 4) (0 1 2 3 4 5))
   ((:x) (:x 0) (:x 0 1) (:x 0 1 2) (:x 0 1 2 3) (:x 0 1 2 3 4) (:x 0 1 2 3 4 5))
   ((:x :y) (:x :y 0) (:x :y 0 1) (:x :y 0 1 2) (:x :y 0 1 2 3) (:x :y 0 1 2 3 4) (:x :y 0 1 2 3 4 5))
   6 13 (3 2 1)))

(deftest rest-forwarder.compose-curry-rcurry
  (list (mapcar (lambda (n) (funcall (%rf-compose #'1+ #'%rf-sum) n 1)) '(0 5))
        (funcall (%rf-compose #'list #'%rf-mv) 1 2 3)
        (funcall (%rf-compose #'%rf-list #'%rf-list))
        (%rf-calls (%rf-curry #'%rf-list))
        (%rf-calls (%rf-curry #'%rf-list :a))
        (%rf-calls (%rf-curry #'%rf-list :a :b :c))
        (%rf-calls (%rf-rcurry #'%rf-list :a :b))
        (funcall (%rf-curry #'- 10) 3) (funcall (%rf-rcurry #'- 10) 3))
  ((2 7) (3) (nil)
   (nil (0) (0 1) (0 1 2) (0 1 2 3) (0 1 2 3 4) (0 1 2 3 4 5))
   ((:a) (:a 0) (:a 0 1) (:a 0 1 2) (:a 0 1 2 3) (:a 0 1 2 3 4) (:a 0 1 2 3 4 5))
   ((:a :b :c) (:a :b :c 0) (:a :b :c 0 1) (:a :b :c 0 1 2) (:a :b :c 0 1 2 3) (:a :b :c 0 1 2 3 4) (:a :b :c 0 1 2 3 4 5))
   ((:a :b) (0 :a :b) (0 1 :a :b) (0 1 2 :a :b) (0 1 2 3 :a :b) (0 1 2 3 4 :a :b) (0 1 2 3 4 5 :a :b))
   7 -7))

(deftest rest-forwarder.other-closures-are-unchanged
  (list (funcall (%rf-uses-rest #'%rf-sum) 1 2 3)
        (funcall (%rf-assigned #'%rf-sum) 1 2))
  ((6 (1 2 3)) (1 2)))

(deftest rest-forwarder.errors
  (flet ((err (thunk) (handler-case (funcall thunk) (type-error (e) (list :type-error (type-error-datum e))) (error (e) (type-of e)))))
    (list (err (lambda () (funcall (%rf-apply #'%rf-sum) 1 :x)))
          (err (lambda () (funcall (%rf-apply 5) 1)))
          (err (lambda () (funcall (%rf-apply1 :not-a-function 1) 2)))
          (err (lambda () (funcall (%rf-compose #'1+ #'%rf-sum) 1 "s")))))
  ((:type-error :x) (:type-error 5) undefined-function (:type-error "s")))

(deftest-compiled-only rest-forwarder.no-allocation-per-call
  (flet ((bytes (fn)
           (funcall fn 1 2)
           (< (/ (min-allocated-bytes-logged (lambda () (dotimes (i 20000) (funcall fn 1 2)))) 20000.0) 8)))
    (list (bytes (%rf-apply #'+)) (bytes (%rf-apply1 #'+ 1)) (bytes (%rf-compose #'1+ #'+))
          (bytes (%rf-curry #'+ 1)) (bytes (%rf-rcurry #'+ 1))))
  (t t t t t))

;; The callee changes its own &REST list destructively, the closure's list is dynamic-extent, and the callee calls the forwarding
;; closure again: every call gets its own arguments and the same values as before.
(defun %rf-mutating (&rest xs) (setf (car xs) :changed) (nconc xs (list :tail)) xs)

(deftest rest-forwarder.destructive-dynamic-extent-and-recursion
  (let* ((fwd (%rf-apply #'%rf-mutating))
         (fwd2 (%rf-apply2 #'%rf-mutating :x :y))
         (cell (list nil))
         (rec (%rf-apply (lambda (n) (if (<= n 0) 0 (+ n (funcall (car cell) (1- n)))))))
         (rec1 (%rf-apply1 (lambda (a n) (if (<= n 0) a (funcall (car cell) (1- n)))) :seed)))
    (setf (car cell) rec)
    (let ((a (funcall rec 100)))
      (setf (car cell) rec1)
      (list (list (funcall fwd 1 2) (funcall fwd 1 2) (funcall fwd2 3) (funcall fwd2 3))
            a (funcall rec1 50))))
  (((:changed 2 :tail) (:changed 2 :tail) (:changed :y 3 :tail) (:changed :y 3 :tail))
   5050 :seed))

;; The marking costs a closure no memory: the fields it needs fit where the object already had room (the entry key is a byte).
(defun %rf-make-many (n y)
  (declare (fixnum n))
  (let ((l nil)) (dotimes (i n) (push (lambda (x) (+ x y)) l)) l))

(deftest-compiled-only rest-forwarder.a-closure-is-no-larger
  (progn
    (%rf-make-many 1000 1)
    (< (/ (min-allocated-bytes-logged (lambda () (%rf-make-many 100000 1))) 100000.0) 220))
  t)
