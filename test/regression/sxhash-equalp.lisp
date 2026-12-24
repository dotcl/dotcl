;;; DOTCL:SXHASH-EQUALP: objects that are EQUALP have the same hash, the hash is a
;;; non-negative fixnum. Libraries whose own hash tables compare with EQUALP (stmx's
;;; GHASH-TABLE) need such a function; SXHASH is not one (it separates "A" and "a").

(defstruct sxe-pair a b)

(deftest sxhash-equalp.equalp-pairs-hash-alike
  (let ((pairs (list (cons "abc" "ABC") (cons 1 1.0) (cons #\a #\A)
                     (cons (list 1 "x" #\b) (list 1.0 "X" #\B))
                     (cons (vector 1 2 3) (vector 1.0 2.0 3.0))
                     (cons (make-sxe-pair :a 1 :b "q") (make-sxe-pair :a 1.0 :b "Q"))
                     (cons 1/2 0.5d0))))
    (mapcar (lambda (p)
              (and (equalp (car p) (cdr p))
                   (= (dotcl:sxhash-equalp (car p)) (dotcl:sxhash-equalp (cdr p)))))
            pairs))
  (t t t t t t t))

(deftest sxhash-equalp.hash-tables
  (let ((a (make-hash-table :test 'equalp)) (b (make-hash-table :test 'equalp)))
    (setf (gethash 1 a) "x" (gethash 1 b) "X")
    (list (equalp a b) (= (dotcl:sxhash-equalp a) (dotcl:sxhash-equalp b))))
  (t t))

(deftest sxhash-equalp.value-is-a-nonnegative-fixnum
  (every (lambda (x) (let ((h (dotcl:sxhash-equalp x))) (and (typep h 'fixnum) (>= h 0))))
         (list nil 0 -5 "s" 'sym (list 1 2) (vector) (make-sxe-pair) 1.5 (expt 10 30)))
  t)

(deftest sxhash-equalp.circular-list-terminates
  (let ((l (list 1 2 3)))
    (setf (cdddr l) l)
    (typep (dotcl:sxhash-equalp l) 'fixnum))
  t)
