;;; The built-in operator method combinations (+, *, MIN, MAX, AND, OR, PROGN, LIST, NCONC, APPEND) and short-form
;;; combinations of user operators give the same values as before, including after a combination is redefined or a generic
;;; function is given another combination, and report the same errors.

(defmacro omc-gf (name comb &rest methods)
  `(progn (defgeneric ,name (x) (:method-combination ,comb))
          ,@(mapcar (lambda (m) `(defmethod ,name ,comb ,@m)) methods)))
(omc-gf omc-plus + (((x integer)) 10) (((x number)) 1) (((x t)) 100))
(define-method-combination omc-times-op :operator *)
(defgeneric omc-times (x) (:method-combination omc-times-op))
(defmethod omc-times omc-times-op ((x integer)) 3)
(defmethod omc-times omc-times-op ((x number)) 5)
(omc-gf omc-min min (((x integer)) 7) (((x number)) 4) (((x t)) 9))
(omc-gf omc-max max (((x integer)) 7) (((x number)) 4) (((x t)) 9))
(omc-gf omc-and and (((x integer)) 1) (((x number)) 2))
(omc-gf omc-or or (((x integer)) nil) (((x number)) :second))
(omc-gf omc-progn progn (((x integer)) 1) (((x number)) 2))
(omc-gf omc-list list (((x integer)) :i) (((x number)) :n) (((x t)) :t))
(omc-gf omc-nconc nconc (((x integer)) (list 1)) (((x number)) (list 2)))
(omc-gf omc-append append (((x integer)) (list 1)) (((x number)) (list 2)))

(deftest operator-method-combination.builtin-values
  (list (omc-plus 1) (omc-plus 1.5) (omc-plus 'a)
        (omc-times 4) (omc-min 5) (omc-max 5)
        (omc-and 3) (omc-or 3) (omc-progn 3) (omc-list 5) (omc-nconc 5) (omc-append 5))
  (111 101 100 15 4 9 2 :second 2 (:i :n :t) (1 2) (1 2)))

(deftest operator-method-combination.one-method-skips-the-operator
  (list (omc-plus 'a) (omc-and 1.5) (omc-or 1.5))
  (100 2 :second))

(omc-gf omc-sum2 + (((x t)) 5))
(defmethod omc-sum2 :around ((x integer)) (list :around (call-next-method)))
(defmethod omc-sum2 :around ((x (eql 3))) (list :eql (call-next-method)))

(deftest operator-method-combination.around
  (list (omc-sum2 1) (omc-sum2 3) (omc-sum2 'a))
  ((:around 5) (:eql (:around 5)) 5))

(deftest operator-method-combination.plus-overflows-into-a-bignum
  (progn (defgeneric omc-big (x) (:method-combination +))
         (defmethod omc-big + ((x integer)) most-positive-fixnum)
         (defmethod omc-big + ((x number)) most-positive-fixnum)
         (defmethod omc-big + ((x t)) 1)
         (list (= (omc-big 1) (+ (* 2 most-positive-fixnum) 1))
               (= (omc-big 1.5) (+ most-positive-fixnum 1))
               (typep (omc-big 1) 'bignum)))
  (t t t))

(deftest operator-method-combination.plus-with-a-ratio-and-a-float
  (progn (defgeneric omc-mix (x) (:method-combination +))
         (defmethod omc-mix + ((x integer)) 1/2)
         (defmethod omc-mix + ((x number)) 0.25d0)
         (list (omc-mix 1) (omc-mix 1.5)))
  (0.75d0 0.25d0))

(deftest operator-method-combination.plus-of-a-non-number-is-a-type-error
  (progn (defgeneric omc-bad (x) (:method-combination +))
         (defmethod omc-bad + ((x integer)) 1)
         (defmethod omc-bad + ((x number)) :not-a-number)
         (handler-case (omc-bad 1) (type-error () :type-error) (error () :other-error)))
  :type-error)

(deftest operator-method-combination.errors
  (progn (defgeneric omc-q (x) (:method-combination +))
         (defmethod omc-q + ((x integer)) 1)
         (defmethod omc-q ((x integer)) 2)
         (list (handler-case (omc-q 1) (error () :invalid-qualifier-error))
               (handler-case (omc-plus (make-hash-table)) (error () :no-method-or-type-error))))
  (:invalid-qualifier-error 100))

(define-method-combination omc-op :operator list)
(defgeneric omc-short (x) (:method-combination omc-op))
(defmethod omc-short omc-op ((x integer)) :int)
(defmethod omc-short omc-op ((x number)) :num)

(deftest operator-method-combination.user-short-form
  (list (omc-short 1) (omc-short 1.5))
  ((:int :num) (:num)))

(deftest operator-method-combination.redefined-combination-takes-effect
  (progn
    (define-method-combination omc-redef :operator +)
    (defgeneric omc-r (x) (:method-combination omc-redef))
    (defmethod omc-r omc-redef ((x integer)) 3)
    (defmethod omc-r omc-redef ((x number)) 4)
    (let ((before (omc-r 1)))
      (define-method-combination omc-redef :operator *)
      (list before (omc-r 1))))
  (7 12))

(deftest operator-method-combination.generic-function-given-another-combination
  (progn
    (defgeneric omc-swap (x) (:method-combination +))
    (defmethod omc-swap + ((x integer)) 2)
    (defmethod omc-swap + ((x number)) 3)
    (let ((a (omc-swap 1)))
      (fmakunbound 'omc-swap)
      (defgeneric omc-swap (x) (:method-combination max))
      (defmethod omc-swap max ((x integer)) 2)
      (defmethod omc-swap max ((x number)) 3)
      (list a (omc-swap 1))))
  (5 3))
