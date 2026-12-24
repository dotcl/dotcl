;;; (FLOOR|TRUNCATE|CEILING|ROUND TREE B), the first value wanted, with TREE a sum, difference or product that may leave
;;; int64: the tree is taken on int64 with an overflow check and the quotient with it; a tree that overflows, a bignum, a ratio
;;; or a float operand takes the generic operations. The second value is unchanged. The answers are those of SBCL.

(defmacro %qt-defs (name op)
  `(progn
     (defun ,name (a b)
       (declare (type (signed-byte 63) a b))
       (list (,op (* a b) 7) (,op (* a b) -7) (,op (+ (* a 31) b) 1000003) (,op (- a (* b b)) 60) (,op (* a b) 1) (,op (* a b) -1)))
     (defun ,(intern (format nil "~A-UNTYPED" name)) (a b d)
       (list (,op (* a b) d) (,op (+ a b) d) (,op (- (* a a) b) d)))))
(%qt-defs %qt-floor floor)
(%qt-defs %qt-truncate truncate)
(%qt-defs %qt-ceiling ceiling)
(%qt-defs %qt-round round)

(defun %qt-vals () (list 0 1 -1 2 -3 7 -7 60 1000003 -1000003 2147483647 -2147483648 4294967296 -4294967297 3037000499 3037000500 -3037000500
                         2305843009213693951 -2305843009213693952 4611686018427387903 -4611686018427387904))
(defun %qt-fold (h x) (mod (+ (* h 1000003) x) 2305843009213693951))
(defun %qt-grid (typed untyped)
  (let ((h 0) (n 0))
    (dolist (a (%qt-vals))
      (dolist (b (%qt-vals))
        (dolist (q (funcall typed a b)) (incf n) (setq h (%qt-fold h q)))
        (dolist (d '(1 -1 7 -60 1000003 4294967296 -4611686018427387904))
          (let ((r (handler-case (funcall untyped a b d) (error () :error))))
            (if (listp r) (dolist (q r) (incf n) (setq h (%qt-fold h q))) (setq h (%qt-fold h 17)))))))
    (list n h)))

(deftest quotient-of-int-tree.floor (%qt-grid #'%qt-floor #'%qt-floor-untyped) (11907 787843542536659063))
(deftest quotient-of-int-tree.truncate (%qt-grid #'%qt-truncate #'%qt-truncate-untyped) (11907 1817237134023594269))
(deftest quotient-of-int-tree.ceiling (%qt-grid #'%qt-ceiling #'%qt-ceiling-untyped) (11907 747992952334495708))
(deftest quotient-of-int-tree.round (%qt-grid #'%qt-round #'%qt-round-untyped) (11907 1950134306218688948))

(defun %qt-hash (h c size) (floor (+ (* h 31) c) size))
(defun %qt-idx (a b n) (floor (* a b) n))
(deftest quotient-of-int-tree.the-shapes
  (list (%qt-hash 123456789 97 1024) (%qt-hash 4611686018427387903 255 65536) (%qt-hash -4611686018427387904 255 65536)
        (%qt-idx 123456789 987654321 1000003) (%qt-idx -123456789 987654321 1000003) (%qt-idx 4611686018427387903 4611686018427387903 97)
        (%qt-idx (expt 2 70) 3 1000) (%qt-idx 1.5d0 4 7) (%qt-idx 7/2 4 7))
  (3737461 2181431069507584 -2181431069507584 121932265315 -121932265316 219254102397511896466366401315780798 3541774862152233910 0 2))

(deftest quotient-of-int-tree.errors
  (list (handler-case (%qt-idx 1 2 0) (division-by-zero () :div0))
        (handler-case (%qt-hash 1 2 0) (division-by-zero () :div0))
        (handler-case (%qt-idx 'a 2 7) (type-error () :type-error))
        (handler-case (%qt-idx 1 "x" 7) (type-error () :type-error))
        (handler-case (%qt-idx 1 2 'z) (type-error () :type-error))
        (%qt-idx -4611686018427387904 1 -1))
  (:DIV0 :DIV0 :TYPE-ERROR :TYPE-ERROR :TYPE-ERROR 4611686018427387904))

(defun %qt-two (a b n) (list (multiple-value-list (floor (* a b) n)) (multiple-value-list (round (+ (* a 31) b) n))
                             (multiple-value-list (ceiling (- a (* b b)) n)) (multiple-value-list (truncate (* a b) n))))
(deftest quotient-of-int-tree.second-value-is-unchanged
  (list (%qt-two 7 9 4) (%qt-two -7 9 4) (%qt-two 4611686018427387903 5 1000) (%qt-two (expt 2 70) 3 1000))
  (((15 3) (56 2) (-18 -2) (15 3)) ((-16 1) (-52 0) (-22 0) (-15 -3)) ((23058430092136939 515) (142962266571249025 -2) (4611686018427388 -122) (23058430092136939 515)) ((3541774862152233910 272) (36598340242239750406 147) (1180591620717411304 -585) (3541774862152233910 272))))
