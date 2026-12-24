;;; (MOD|REM TREE D) with TREE a sum, difference or product of fixnums that may leave int64, and D a fixnum, is
;;; computed on an int64 with an overflow check and gives a fixnum; a tree that overflows takes the generic path. Every
;;; sign, a zero divisor, products that are bignums, and several contexts that use the result agree with SBCL.

(defun %mt-ints () (list 0 1 -1 2 -2 7 -7 60 -60 2147483647 -2147483648 4294967296 -4294967297 2305843009213693951 -2305843009213693952 1000000007 -1000000007))
(defun %mt-divs () (list 1 -1 2 -2 7 -7 60 1000000007 -1000000007 4294967296 2305843009213693951 -2305843009213693952))
(defun %mt-fn (a b d)
  (declare (type (signed-byte 62) a b d))
  (let ((v (vector 10 20 30 40)))
    (list (mod (+ a b) d) (rem (+ a b) d) (mod (* a b) d) (rem (* a b) d) (mod (- a (* b b)) d) (rem (+ (* a 31) b) d)
          (+ 1 (mod (+ a b) d)) (logand 255 (mod (* a b) 1000)) (aref v (mod (+ a b 7) 4))
          (if (> (mod (+ a b) d) 5) 1 0) (mod (+ a b) 60) (rem (* a b) -7) (mod (- (+ a b)) 1000000007))))
(defun %mt-err (thunk) (handler-case (funcall thunk) (division-by-zero () :div0) (error () :error)))
(defun %mt-fold (h x) (mod (+ (* h 1000003) (if (integerp x) x (if (eq x :div0) 17 19))) 2305843009213693951))
(defun %mt-all ()
  (let ((h 0) (n 0) (samples '()))
    (dolist (a (%mt-ints))
      (dolist (b (%mt-ints))
        (dolist (d (%mt-divs))
          (let ((r (%mt-err (lambda () (%mt-fn a b d)))))
            (incf n)
            (when (member n '(1 100 1000 2000 2500 3000 3468)) (push r samples))
            (if (listp r) (dolist (x r) (setq h (%mt-fold h x))) (setq h (%mt-fold h r)))))))
    (list n h (%mt-err (lambda () (%mt-fn 5 6 0))) (reverse samples))))

(deftest mod-of-int-tree.boundaries
  (%mt-all)
  (3468 916614395068884539 :DIV0
 ((0 0 0 0 0 0 1 0 40 0 0 0 0) (0 0 0 0 0 0 1 0 40 0 0 0 60)
  (-1 1 0 0 -1 1 0 218 10 0 45 -5 2)
  (220276633 220276633 21818568 21818568 335575380 644785595 220276634 41 20 1
   38 1 779723374)
  (-1 -1 0 0 -1 -1 0 82 10 0 41 3 294967271)
  (-2305843004918726656 -2305843004918726656 0 0 0 -2305843004918726656
   -2305843004918726655 208 40 0 44 -1 777825740)
  (-2000000014 -2000000014 -1305842995213693903 1000000014000000049
   -1000000015000000056 -32000000224 -2000000013 49 20 0 26 1 0))))
