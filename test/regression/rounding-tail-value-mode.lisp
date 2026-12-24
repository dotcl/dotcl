;;; FLOOR / TRUNCATE / CEILING / ROUND and INTERN at the tail of a function answer their caller's value mode:
;;; a caller that wants one value no longer gets a 40 B MvReturn built and taken apart (local-time's
;;; timestamp-microsecond, (defun f (a b) (floor a b))). Same values for every way of calling.

(require "dotcl-thread")

(defun %rt-bytes (thunk)
  (funcall thunk)
  (min-allocated-bytes-logged thunk 3))

(declaim (notinline rt-floor rt-trunc rt-ceil rt-round rt-floor1 rt-intern1 rt-intern2 rt-floor-if))
(defun rt-floor (a b) (floor a b))
(defun rt-trunc (a b) (truncate a b))
(defun rt-ceil (a b) (ceiling a b))
(defun rt-round (a b) (round a b))
(defun rt-floor1 (a) (floor a))
(defun rt-intern1 (s) (intern s))
(defun rt-intern2 (s p) (intern s p))
(defun rt-floor-if (a b f) (if f (floor a b) (values 0 0)))

(defmacro %rt-loop (form) `(lambda () (let ((s nil)) (dotimes (i 10000) (setq s ,form)) s)))

(deftest-compiled-only rounding-tail-value-mode.no-values-record
  (list (< (%rt-bytes (%rt-loop (rt-floor 100 7))) 100000)
        (< (%rt-bytes (%rt-loop (rt-trunc 100 7))) 100000)
        (< (%rt-bytes (%rt-loop (rt-ceil 100 7))) 100000)
        (< (%rt-bytes (%rt-loop (rt-round 100 7))) 100000)
        (< (%rt-bytes (%rt-loop (rt-floor1 7))) 100000)
        (< (%rt-bytes (%rt-loop (rt-intern1 "RT-SYM"))) 100000)
        (< (%rt-bytes (%rt-loop (rt-intern2 "RT-SYM" :keyword))) 100000)
        (< (%rt-bytes (%rt-loop (rt-floor-if 100 7 t))) 100000))
  (t t t t t t t t))

(deftest rounding-tail-value-mode.values
  (list (multiple-value-list (rt-floor 100 7)) (multiple-value-list (rt-floor -100 7))
        (multiple-value-list (rt-floor 100 -7)) (multiple-value-list (rt-trunc -100 7))
        (multiple-value-list (rt-ceil 100 7)) (multiple-value-list (rt-ceil -100 7))
        (multiple-value-list (rt-round 100 7)) (multiple-value-list (rt-round 7 2))
        (multiple-value-list (rt-round 5 2)) (multiple-value-list (rt-round -5 2))
        (multiple-value-list (rt-floor 7 7)) (multiple-value-list (rt-floor 0 5))
        (multiple-value-list (rt-floor 4611686018427387903 1))
        (multiple-value-list (rt-floor 4611686018427387904 2))
        (multiple-value-list (rt-floor (expt 10 30) 7))
        (multiple-value-list (rt-floor 7/2 1)) (multiple-value-list (rt-floor 1/3 1/7))
        (multiple-value-list (rt-floor 7.5d0 2)) (multiple-value-list (rt-trunc -7.5 2))
        (multiple-value-list (rt-floor1 7.5d0)) (multiple-value-list (rt-floor1 -7)) (multiple-value-list (rt-floor1 7/2))
        (rt-floor 100 7) (list (rt-round 7 2))
        (multiple-value-bind (q r) (rt-floor 100 7) (list q r))
        (multiple-value-bind (q r) (rt-ceil -100 7) (list q r))
        (multiple-value-call #'list (rt-floor 9 4) (rt-floor 9 4))
        (nth-value 1 (rt-trunc 9 4))
        (multiple-value-list (funcall #'rt-round 9 4))
        (multiple-value-list (rt-floor-if 9 4 t)) (multiple-value-list (rt-floor-if 9 4 nil)))
  ((14 2) (-15 5) (-15 -5) (-14 -2) (15 -5) (-14 -2) (14 2) (4 -1) (2 1) (-2 -1) (1 0) (0 0)
   (4611686018427387903 0) (2305843009213693952 0) (142857142857142857142857142857 1)
   (3 1/2) (2 1/21) (3 1.5d0) (-3 -1.5) (7 0.5d0) (-7 0) (3 1/2) 14 (4) (14 2) (-14 -2) (2 1 2 1) 1
   (2 1) (2 1) (0 0)))

(deftest rounding-tail-value-mode.errors
  (list (handler-case (rt-floor 1 0) (division-by-zero () :div0))
        (handler-case (rt-trunc 1 0) (division-by-zero () :div0))
        (handler-case (rt-round 1 0) (division-by-zero () :div0))
        (handler-case (rt-ceil :x 1) (error () :type-error))
        (handler-case (rt-floor1 'a) (error () :type-error)))
  (:div0 :div0 :div0 :type-error :type-error))

(defun %rt-sn (l) (list (symbol-name (first l)) (second l)))
(deftest rounding-tail-value-mode.intern
  (list (%rt-sn (multiple-value-list (rt-intern1 "RT-TAIL-FRESH-A")))
        (%rt-sn (multiple-value-list (rt-intern1 "RT-TAIL-FRESH-A")))
        (%rt-sn (multiple-value-list (rt-intern2 "CAR" :cl)))
        (%rt-sn (multiple-value-list (rt-intern2 "RT-TAIL-KW" :keyword)))
        (%rt-sn (multiple-value-list (rt-intern2 "RT-TAIL-KW" "KEYWORD")))
        (eq (rt-intern1 "RT-TAIL-FRESH-A") (intern "RT-TAIL-FRESH-A"))
        (eq (symbol-package (rt-intern2 "RT-TAIL-KW" :keyword)) (find-package "KEYWORD"))
        (multiple-value-bind (s st) (rt-intern1 "RT-TAIL-FRESH-A") (list (symbol-name s) st))
        (nth-value 1 (rt-intern2 "RT-TAIL-FRESH-B" :keyword))
        (symbol-name (rt-intern1 "RT-TAIL-FRESH-A")))
  (("RT-TAIL-FRESH-A" nil) ("RT-TAIL-FRESH-A" :internal) ("CAR" :external) ("RT-TAIL-KW" nil)
   ("RT-TAIL-KW" :external) t t ("RT-TAIL-FRESH-A" :internal) nil "RT-TAIL-FRESH-A"))

(deftest rounding-tail-value-mode.threads
  (let* ((ths (loop for k below 4
                    collect (let ((k k))
                              (dotcl-thread:make-thread
                               (lambda ()
                                 (let ((ok t))
                                   (dotimes (i 3000)
                                     (multiple-value-bind (q r) (rt-floor (+ i 100) (+ k 3))
                                       (unless (and (= q (floor (+ i 100) (+ k 3))) (= r (mod (+ i 100) (+ k 3)))) (setq ok nil)))
                                     (unless (= (rt-round (* 2 i) 2) i) (setq ok nil))
                                     (unless (eq (rt-intern1 "CAR") (quote car)) (setq ok nil)))
                                   ok))))))
         (results (mapcar #'dotcl-thread:thread-join ths)))
    results)
  (t t t t))
