;;; LOOP with several arithmetic FOR clauses or WITH variables whose initial values are not proven to be fixnums: the counters
;;; may be held raw only while the values fit; initial values at and past the fixnum edges, 2^62, 2^63 and 2^64, negative steps and
;;; empty ranges all give the generic answer.

(declaim (notinline lg-sum2 lg-with lg-down lg-three lg-count))
(defun lg-sum2 (a b c)
  (let ((sum 0))
    (loop for i from a below (+ a c)
          for j from b below (+ b c)
          do (incf sum (+ i j)))
    sum))
(defun lg-with (a c)
  (loop with lo = a
        with hi = (+ a c)
        for i from lo below hi
        sum i))
(defun lg-down (a b c)
  (let ((sum 0))
    (loop for i from a above (- a c) by 1
          for j downfrom b above (- b c)
          do (incf sum (- i j)))
    sum))
(defun lg-three (a b c)
  (let ((acc nil))
    (loop for i from a below (+ a c)
          for j from b below (+ b c)
          for k from (+ a b) below (+ a b c)
          do (push (list i j k) acc))
    (nreverse acc)))
(defun lg-count (a c)
  (let ((n 0))
    (loop for i from a below (+ a c) by 2 for j from 0 do (incf n j))
    n))

(deftest loop-guard.lg-sum2
  (list
    (lg-sum2 100000 200000 3)
    (lg-sum2 0 0 0)
    (lg-sum2 0 0 5)
    (lg-sum2 -3 -7 4)
    (lg-sum2 4611686018427387900 4611686018427387900 7)
    (lg-sum2 -4611686018427387905 5 6)
    (lg-sum2 9223372036854775800 0 12)
    (lg-sum2 0 9223372036854775800 12)
    (lg-sum2 -9223372036854775810 -9223372036854775810 5)
    (lg-sum2 18446744073709551610 1 8)
    (lg-sum2 5 5 -2))
  (900006 0 20 -28 64563604257983430642 -27670116110564327370
   110680464442257309732 110680464442257309732 -92233720368547758080
   147573952589676412944 0))

(deftest loop-guard.lg-with
  (list
    (lg-with 0 5)
    (lg-with -2 5)
    (lg-with 4611686018427387900 8)
    (lg-with 9223372036854775805 6)
    (lg-with 18446744073709551612 5)
    (lg-with -9223372036854775808 4)
    (lg-with 5 0))
  (10 0 36893488147419103228 55340232221128654845 92233720368547758070
   -36893488147419103226 0))

(deftest loop-guard.lg-down
  (list
    (lg-down 5 5 3)
    (lg-down 0 0 4)
    (lg-down 4611686018427387905 -4611686018427387905 4)
    (lg-down -9223372036854775805 9223372036854775805 5)
    (lg-down 3 3 0))
  (0 0 36893488147419103240 -92233720368547758050 0))

(deftest loop-guard.lg-three
  (list
    (lg-three 1 2 3)
    (lg-three 4611686018427387900 4611686018427387900 5)
    (lg-three 9223372036854775806 -9223372036854775806 4)
    (lg-three 0 0 0))
  (((1 2 3) (2 3 4) (3 4 5))
   ((4611686018427387900 4611686018427387900 9223372036854775800)
    (4611686018427387901 4611686018427387901 9223372036854775801)
    (4611686018427387902 4611686018427387902 9223372036854775802)
    (4611686018427387903 4611686018427387903 9223372036854775803)
    (4611686018427387904 4611686018427387904 9223372036854775804))
   ((9223372036854775806 -9223372036854775806 0)
    (9223372036854775807 -9223372036854775805 1)
    (9223372036854775808 -9223372036854775804 2)
    (9223372036854775809 -9223372036854775803 3))
   NIL))

(deftest loop-guard.lg-count
  (list
    (lg-count 0 10)
    (lg-count 4611686018427387900 9)
    (lg-count 9223372036854775800 20)
    (lg-count -5 0))
  (10 10 45 0))

(deftest loop-guard.effect-in-bound
  (let ((n 0))
    (list (let ((sum 0))
            (loop for i from (incf n) below (prog1 (+ n 2) (incf n))
                  do (incf sum i))
            (list sum n))))
  ((3 2)))
