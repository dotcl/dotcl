;;; MIN and MAX of two integers that are not known at compile time: a pair of fixnums is compared directly (the
;;; runtime counts those answers in MinMaxFixnumHits), every other pair (bignums, ratios, floats, mixed) still
;;; goes through the generic comparison and does not count, and the result is the object the generic path picks
;;; (the first of two equal arguments).

(declaim (notinline %mm-min %mm-max))
(defun %mm-min (a b) (min a b))
(defun %mm-max (a b) (max a b))
(declaim (notinline %mm-min3 %mm-max3))
(defun %mm-min3 (a b c) (min a b c))
(defun %mm-max3 (a b c) (max a b c))
(defun %mm-hits () (dotnet:static "DotCL.Runtime" "MinMaxFixnumHits"))

(defmacro %mm-counted (&body forms)
  `(let ((before (%mm-hits)))
     (let ((values (list ,@forms)))
       (list values (- (%mm-hits) before)))))

(deftest min-max-fixnum-pairs.fixnums-take-the-direct-path
  (%mm-counted (%mm-min 5 9) (%mm-min 9 5) (%mm-min -3 4) (%mm-min -7 -2) (%mm-min 0 0)
               (%mm-max 5 9) (%mm-max 9 5) (%mm-max -3 4) (%mm-max -7 -2) (%mm-max 0 0)
               (%mm-min most-positive-fixnum most-negative-fixnum)
               (%mm-max most-positive-fixnum most-negative-fixnum))
  ((5 5 -3 -7 0 9 9 4 -2 0 #.most-negative-fixnum #.most-positive-fixnum) 12))

(deftest min-max-fixnum-pairs.other-numbers-do-not
  (%mm-counted (%mm-min 3 (expt 10 30)) (%mm-max 3 (expt 10 30)) (%mm-min (- (expt 10 30)) 3)
               (%mm-min 1/2 1/3) (%mm-max 1/2 1/3) (%mm-min 2 2.5d0) (%mm-max 2 2.5d0)
               (%mm-min 3 3.0d0) (%mm-max 3 3.0d0) (%mm-min 7 7/2) (%mm-max 7 7/2))
  ((3 #.(expt 10 30) #.(- (expt 10 30)) 1/3 1/2 2 2.5d0 3 3 7/2 7) 0))

(deftest min-max-fixnum-pairs.several-arguments
  (%mm-counted (%mm-min3 8 3 5) (%mm-max3 8 3 5) (%mm-min3 2 2.5d0 1) (%mm-max3 1 5 (expt 10 30)))
  ((3 8 1 #.(expt 10 30)) 6))

(deftest min-max-fixnum-pairs.type-errors
  (list (handler-case (%mm-min 1 :a) (type-error () :type-error))
        (handler-case (%mm-max "x" 2) (type-error () :type-error)))
  (:type-error :type-error))
