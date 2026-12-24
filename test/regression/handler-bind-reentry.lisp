;;; HANDLER-BIND entered again from the same frame (a loop) or recursively: each entry sees its own handler, an outer handler is
;;; still reached after an inner one declines, and a non-local exit leaves no handler behind.

(defvar *hbr-log* nil)

(declaim (notinline hbr-loop hbr-recurse hbr-decline hbr-nested hbr-exit hbr-two hbr-capture hbr-type))

(defun hbr-loop (n)
  (let ((seen nil))
    (dotimes (i n)
      (ignore-errors
       (handler-bind ((error (lambda (c) (declare (ignore c)) (push i seen))))
         (error "x"))))
    (nreverse seen)))

(defun hbr-recurse (depth)
  (if (zerop depth)
      (handler-case (error "bottom") (error () 0))
      (handler-bind ((error (lambda (c) (declare (ignore c)) (setq *hbr-log* (cons depth *hbr-log*)))))
        (+ 1 (hbr-recurse (1- depth))))))

(defun hbr-decline ()
  (let ((log nil))
    (handler-case
        (handler-bind ((error (lambda (c) (declare (ignore c)) (push :outer log))))
          (dotimes (i 2)
            (handler-bind ((error (lambda (c) (declare (ignore c)) (push (list :inner i) log))))
              (when (= i 1) (error "boom")))))
      (error () (push :caught log)))
    (nreverse log)))

(defun hbr-nested ()
  (let ((log nil))
    (ignore-errors
     (handler-bind ((error (lambda (c) (declare (ignore c)) (push :a log))))
       (handler-bind ((error (lambda (c) (declare (ignore c)) (push :b log))))
         (error "x"))))
    (ignore-errors
     (handler-bind ((error (lambda (c) (declare (ignore c)) (push :c log))))
       (error "y")))
    (nreverse log)))

(defun hbr-exit (n)
  (dotimes (i n)
    (block out
      (handler-bind ((error (lambda (c) (declare (ignore c)) (return-from out i))))
        (error "x"))))
  (handler-case (error "after") (error () :no-stale-handler)))

(defun hbr-two (n)
  (let ((out nil))
    (dotimes (i n)
      (ignore-errors
       (handler-bind ((error (lambda (c) (declare (ignore c)) (push (list :e i) out)))
                      (warning (lambda (c) (declare (ignore c)) (push (list :w i) out))))
         (signal (quote simple-warning) :format-control "w")
         (error "x"))))
    (nreverse out)))

(defun hbr-capture (n)
  (let ((fns nil))
    (dotimes (i n)
      (let ((k (* i 10)))
        (ignore-errors
         (handler-bind ((error (lambda (c) (declare (ignore c)) (push k fns))))
           (error "x")))))
    (nreverse fns)))

(defun hbr-type (n)
  (let ((hits nil))
    (dotimes (i n)
      (if (evenp i)
          (ignore-errors
           (handler-bind ((arithmetic-error (lambda (c) (declare (ignore c)) (push (list :arith i) hits))))
             (/ 1 0)))
          (ignore-errors
           (handler-bind ((type-error (lambda (c) (declare (ignore c)) (push (list :type i) hits))))
             (car 5)))))
    (nreverse hits)))

(deftest handler-bind-reentry.loop (hbr-loop 4) (0 1 2 3))
(deftest handler-bind-reentry.recurse
  (progn (setq *hbr-log* nil) (list (hbr-recurse 3) *hbr-log*))
  (3 nil))
(deftest handler-bind-reentry.decline (hbr-decline) ((:inner 1) :outer :caught))
(deftest handler-bind-reentry.nested (hbr-nested) (:b :a :c))
(deftest handler-bind-reentry.exit (hbr-exit 3) :no-stale-handler)
(deftest handler-bind-reentry.two (hbr-two 2) ((:w 0) (:e 0) (:w 1) (:e 1)))
(deftest handler-bind-reentry.capture (hbr-capture 3) (0 10 20))
(deftest handler-bind-reentry.type (hbr-type 4) ((:arith 0) (:type 1) (:arith 2) (:type 3)))
(deftest handler-bind-reentry.depth-restored
  (let ((d0 (values (dotcl:%handler-cluster-depth))))
    (hbr-loop 3) (hbr-exit 2) (hbr-decline)
    (= d0 (values (dotcl:%handler-cluster-depth))))
  t)
