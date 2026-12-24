;;; regression: skip-under-interp
;;; A DEFUN with a double-float parameter it reads in a native float position gets the typed entry
;;; too, and when the body's result type is inferred as a double or a fixnum the result is raw: a
;;; call from compiled code passes the doubles and takes the result without a box (24 bytes each).
;;; The answers do not change: the same as the generic operation for every float and fixnum, a type
;;; error for a parameter outside its type, and a double read only generically (here PRINC-TO-STRING
;;; of it) keeps its object slot and its ordinary entry.

(defun %ted-sig (name) (dotcl::%typed-entry-signature (fdefinition name)))
(defun %ted-bytes (thunk)
  (funcall thunk)
  (min-allocated-bytes-logged thunk 3))

(defun %ted-hyp (x y) (declare (type double-float x y)) (+ (* x x) (* y y)))
(defun %ted-scale (i f) (declare (type fixnum i) (type double-float f)) (* f i))
(defun %ted-quot (i f) (declare (type fixnum i) (type double-float f)) (/ i f))
(defun %ted-generic-use (x) (declare (type double-float x)) (princ-to-string x))
(defun %ted-mixed (x s) (declare (type double-float x) (type single-float s)) (+ x s))
(defun %ted-fixnum-result (buf i) (declare (type (simple-array (unsigned-byte 8) (*)) buf) (type fixnum i)) (aref buf i))

(deftest-emitting-only typed-entry-double.signatures
  (mapcar #'%ted-sig '(%ted-hyp %ted-scale %ted-quot %ted-generic-use %ted-mixed %ted-fixnum-result))
  ("DD>D" "LD>D" "OD>D" nil nil "OL>O"))

(defun %ted-loop (n)
  (declare (type fixnum n))
  (let ((s 0d0) (x 1.5d0) (y 2.5d0)) (declare (type double-float s x y))
    (dotimes (i n) (incf s (%ted-hyp x y)) (incf s (%ted-scale i y)))
    s))

(deftest-compiled-only typed-entry-double.no-allocation
  (list (< (%ted-bytes (lambda () (%ted-loop 100000))) 100000)
        (%ted-loop 4))
  (t 49.0d0))

(defmacro %ted-err (form)
  `(handler-case ,form (type-error (c) (list :type-error (type-error-datum c))) (error (c) (list :error (type-of c)))))

(deftest typed-entry-double.values
  (list (%ted-hyp 3d0 4d0) (%ted-hyp 0d0 -0d0) (%ted-hyp 1d200 1d200) (%ted-scale 3 1.5d0)
        (%ted-scale most-positive-fixnum 1d0) (%ted-scale most-negative-fixnum 0.5d0)
        (%ted-quot 7 2d0) (%ted-quot 1 4d0)
        (%ted-generic-use 1.5d0)
        (%ted-fixnum-result (make-array 3 :element-type '(unsigned-byte 8) :initial-contents '(5 6 7)) 2)
        (%ted-err (%ted-hyp 1 2d0)) (%ted-err (%ted-hyp 1d0 'a)) (%ted-err (%ted-hyp 1f0 2d0))
        (%ted-err (%ted-scale 1.5d0 2d0)) (%ted-err (%ted-scale 1 2))
        (let ((v (%ted-quot 1 0d0))) (if (> v most-positive-double-float) :infinity v)))
  (25.0d0 0.0d0 #.(+ (* 1d200 1d200) (* 1d200 1d200)) 4.5d0
   #.(* (float most-positive-fixnum 1d0) 1d0) #.(* 0.5d0 (float most-negative-fixnum 1d0))
   3.5d0 0.25d0
   "1.5d0"
   7
   (:type-error 1) (:type-error a) (:type-error 1.0)
   (:type-error 1.5d0) (:type-error 2)
   :infinity))

;; The same as the generic operation, for every fixnum and double that matters.
(deftest typed-entry-double.same-as-generic
  (let ((ints (list 0 1 -1 3 7 (expt 2 24) (1+ (expt 2 53)) most-positive-fixnum most-negative-fixnum))
        (floats (list 0d0 -0d0 1.5d0 -3.25d0 1d-300 1d308 0.1d0))
        (bad '()))
    (dolist (i ints)
      (dolist (f floats)
        (let ((a (handler-case (list (%ted-scale i f) (%ted-hyp f f))
                   (floating-point-overflow () :overflow)))
              (b (handler-case (list (* f (identity i)) (+ (* (identity f) f) (* f (identity f))))
                   (floating-point-overflow () :overflow))))
          (unless (equal a b) (push (list i f a b) bad)))))
    bad)
  nil)

(defun %ted-redef (x y) (declare (type double-float x y)) (+ x y))
(defun %ted-redef-caller (x y) (declare (type double-float x y)) (%ted-redef x y))
(deftest-compiled-only typed-entry-double.redefinition
  (list (%ted-sig '%ted-redef) (%ted-redef-caller 1d0 2d0)
        (progn (eval '(defun %ted-redef (x y) (* x y))) (%ted-sig '%ted-redef))
        (%ted-redef-caller 3d0 4d0)
        (progn (eval '(defun %ted-redef (x y) (declare (type double-float x y)) (- x y))) (%ted-sig '%ted-redef))
        (%ted-redef-caller 5d0 1d0))
  ("DD>D" 3.0d0 nil 12.0d0 "DD>D" 4.0d0))

(defun %ted-traced (x y) (declare (type double-float x y)) (+ x y))
(defun %ted-traced-caller (x y) (declare (type double-float x y)) (%ted-traced x y))
(deftest typed-entry-double.trace-funcall-apply
  (let ((out (make-string-output-stream)))
    (list (%ted-traced-caller 1d0 2d0)
          (progn (eval '(trace %ted-traced)) (let ((*trace-output* out)) (%ted-traced-caller 3d0 4d0)))
          (progn (eval '(untrace %ted-traced)) (%ted-traced-caller 5d0 6d0))
          (plusp (length (get-output-stream-string out)))
          (funcall #'%ted-traced 1d0 1d0) (apply #'%ted-traced '(2d0 2d0)) (mapcar #'%ted-traced '(1d0 2d0) '(3d0 4d0))))
  (3.0d0 7.0d0 11.0d0 t 2.0d0 4.0d0 (4.0d0 6.0d0)))

(deftest typed-entry-double.threads
  (progn
    (require "dotcl-thread")
    (let* ((results (make-array 4 :initial-element nil))
           (ths (loop for k below 4
                      collect (let ((k k))
                                (funcall (intern "MAKE-THREAD" "DOTCL-THREAD")
                                         (lambda () (setf (svref results k) (%ted-loop 1000))))))))
      (dolist (th ths) (funcall (intern "THREAD-JOIN" "DOTCL-THREAD") th))
      (coerce results 'list)))
  (#1=#.(let ((s 0d0)) (dotimes (i 1000) (incf s (+ (* 1.5d0 1.5d0) (* 2.5d0 2.5d0))) (incf s (* 2.5d0 i))) s)
   #1# #1# #1#))

;; A function loaded from a fasl got its entry in another process: a caller compiled afterwards finds
;; the signature on the function itself.
(setf (symbol-function '%ted-live) #'%ted-hyp)
(defun %ted-live-loop (n)
  (declare (type fixnum n))
  (let ((s 0d0) (x 1.5d0) (y 2.5d0)) (declare (type double-float s x y))
    (dotimes (i n) (incf s (%ted-live x y)))
    s))
(deftest-compiled-only typed-entry-double.entry-found-on-the-function
  (list (%ted-sig '%ted-live)
        (< (%ted-bytes (lambda () (%ted-live-loop 100000))) 100000)
        (%ted-live-loop 4))
  ("DD>D" t 34.0d0))

;;; The result type is inferred for more than + - * / : ABS, MIN, MAX, SIN, COS, ATAN, EXP, EXPT with an
;;; integer literal power, FLOAT with a double prototype, and SQRT of a sum of squares (never
;;; negative). SQRT of anything else may be a complex number and stays an object.
(defun %ted-abs (x) (declare (type double-float x)) (abs x))
(defun %ted-min (x y) (declare (type double-float x y)) (min x y))
(defun %ted-max3 (x y z) (declare (type double-float x y z)) (max x y z))
(defun %ted-sin (x) (declare (type double-float x)) (+ (sin x) (cos x)))
(defun %ted-atan2 (y x) (declare (type double-float y x)) (atan y x))
(defun %ted-exp (x) (declare (type double-float x)) (exp x))
(defun %ted-expt2 (x) (declare (type double-float x)) (expt (* x 1d0) 2))
(defun %ted-float (i f) (declare (type fixnum i) (type double-float f)) (+ f (float (+ i 1) 1d0)))
(defun %ted-norm (x y) (declare (type double-float x y)) (sqrt (+ (* x x) (* y y))))
(defun %ted-sqrt (x) (declare (type double-float x)) (sqrt x))
(defun %ted-log (x) (declare (type double-float x)) (log x))
(defun %ted-expt-d (x y) (declare (type double-float x y)) (expt x y))

(deftest-emitting-only typed-entry-double.inferred-results
  (mapcar #'%ted-sig '(%ted-abs %ted-min %ted-max3 %ted-sin %ted-atan2 %ted-exp %ted-expt2 %ted-float
                       %ted-norm %ted-sqrt %ted-log %ted-expt-d))
  ;; %TED-EXPT-D reads both parameters only inside EXPT, which is not a native float operation: no entry.
  ("D>D" "DD>D" "DDD>D" "D>D" "DD>D" "D>D" "D>D" "LD>D" "DD>D" "D>O" "D>O" nil))

(defun %ted-loop2 (n)
  (declare (type fixnum n))
  (let ((s 0d0) (x 3d0) (y -4d0)) (declare (type double-float s x y))
    (dotimes (i n)
      (incf s (%ted-norm x y)) (incf s (%ted-abs y)) (incf s (%ted-min x y)) (incf s (%ted-expt2 x)))
    s))
(deftest-compiled-only typed-entry-double.inferred-results-no-allocation
  (list (< (%ted-bytes (lambda () (%ted-loop2 100000))) 100000)
        (%ted-loop2 3))
  (t 42.0d0))

(deftest typed-entry-double.inferred-results-values
  (list (%ted-abs -2.5d0) (%ted-abs -0d0) (%ted-min 1d0 -1d0) (%ted-max3 1d0 5d0 3d0)
        (%ted-sin 0d0) (%ted-atan2 1d0 1d0) (%ted-exp 0d0) (%ted-expt2 -3d0) (%ted-float 2 0.5d0)
        (%ted-norm 3d0 4d0) (%ted-norm 0d0 0d0) (%ted-norm 1d200 1d200)
        ;; not provably real: still the generic answer, a complex number
        (%ted-sqrt 4d0) (%ted-sqrt -4d0) (%ted-log 1d0) (%ted-log -1d0) (%ted-expt-d 2d0 3d0) (%ted-expt-d -8d0 (/ 1d0 3d0)))
  (2.5d0 0d0 -1d0 5d0 1d0 #.(atan 1d0 1d0) 1d0 9d0 3.5d0
   5d0 0d0 #.(sqrt (+ (* 1d200 1d200) (* 1d200 1d200)))
   2d0 #c(0d0 2d0) 0d0 #c(0d0 3.141592653589793d0) 8d0 #.(expt -8d0 (/ 1d0 3d0))))
