;;; An undeclared variable that a loop only steps (see the guard split of a stepped LET variable) is a long
;;; slot also when the loop is written with a macro that takes &ENVIRONMENT, as ITERATE's ITER does: the
;;; analysis used to give the whole LET up at such a macro, and every step made a Fixnum. The answers, the
;;; bignum a step past the fixnum range makes, closures that capture the counter and steps that are not
;;; constants are as before.

;; Takes &ENVIRONMENT, asks it only for macro expansion (as ITER does): the analysis expands it itself.
(defmacro esc-loop (&environment env &body body)
  (let ((end (gensym "END")) (top (gensym "TOP")))
    (macroexpand-1 '(progn) env)
    `(block nil (tagbody ,top ,@body (go ,top) ,end))))

(defun esc-aux (n &aux (cnt 0)) (declare (fixnum n))
  (let ((k 0)) (declare (fixnum k))
    (esc-loop (when (>= (setq k (+ k 1)) n) (return)) (incf cnt)))
  (if (zerop cnt) -1 cnt))

(defun esc-let (n) (declare (fixnum n))
  (let ((cnt 0) (k 0)) (declare (fixnum k))
    (esc-loop (when (>= (setq k (+ k 1)) n) (return)) (incf cnt) (incf cnt 2))
    (if (zerop cnt) -1 cnt)))

(defun esc-step-var (n step) (declare (fixnum n step))
  (let ((cnt 0) (k 0)) (declare (fixnum k))
    (esc-loop (when (>= (setq k (+ k 1)) n) (return)) (incf cnt step))
    cnt))

(defun esc-captured (n) (declare (fixnum n))
  (let ((cnt 0) (k 0) (fns nil)) (declare (fixnum k))
    (esc-loop (when (>= (setq k (+ k 1)) n) (return)) (incf cnt) (when (= k 3) (push (lambda () cnt) fns)))
    (list cnt (funcall (car fns)))))

(defun esc-from (start n) (declare (fixnum n))
  (let ((cnt start) (k 0)) (declare (fixnum k))
    (esc-loop (when (>= (setq k (+ k 1)) n) (return)) (incf cnt))
    cnt))

(defun esc-declared (n) (declare (fixnum n))
  (let ((cnt 0) (k 0)) (declare (fixnum k) (type (integer 0 1000000000) cnt))
    (esc-loop (when (>= (setq k (+ k 1)) n) (return)) (incf cnt))
    cnt))

(deftest env-macro-step-counter.values
  (list (esc-aux 11) (esc-aux 1) (esc-let 11) (esc-step-var 11 0) (esc-step-var 11 -3) (esc-step-var 11 7)
        (esc-captured 6) (esc-from 100 11) (esc-declared 11))
  (10 -1 30 0 -30 70 (5 5) 110 10))

(deftest env-macro-step-counter.past-the-fixnum-range
  (list (esc-from (- most-positive-fixnum 3) 11) (esc-from most-positive-fixnum 3) (esc-from (- (expt 2 62) 2) 5)
        (esc-step-var 11 most-positive-fixnum) (esc-from most-negative-fixnum 3))
  (#.(+ (- most-positive-fixnum 3) 10) #.(+ most-positive-fixnum 2) #.(+ (- (expt 2 62) 2) 4)
   #.(* 10 most-positive-fixnum) #.(+ most-negative-fixnum 2)))

(defun esc-big-loop (n) (declare (fixnum n))
  (let ((cnt 0) (k 0)) (declare (fixnum k))
    (esc-loop (when (>= (setq k (+ k 1)) n) (return)) (incf cnt))
    (if (zerop cnt) -1 1)))

(defun esc-aux-big (n &aux (cnt 0)) (declare (fixnum n))
  (let ((k 0)) (declare (fixnum k))
    (esc-loop (when (>= (setq k (+ k 1)) n) (return)) (incf cnt)))
  (if (zerop cnt) -1 1))

(deftest-compiled-only env-macro-step-counter.no-boxing
  (progn (esc-big-loop 2000) (esc-aux-big 2000)
         ;; a Fixnum a step (24 bytes) past the small-integer cache (262144), before; none now
         (list (< (min-allocated-bytes (lambda () (esc-big-loop 400000))) 100000)
               (< (min-allocated-bytes (lambda () (esc-aux-big 400000))) 100000)))
  (t t))
