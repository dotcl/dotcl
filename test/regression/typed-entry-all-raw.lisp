;;; regression: skip-under-interp
;;; A DEFUN whose required parameters are all declared integers it reads natively (no array
;;; parameter) gets the typed entry of declared-typed-entry.lisp too, and a call with fixnum
;;; arguments passes them raw: no box for an argument above the small-integer cache. The answers do
;;; not change: a result past fixnum is a bignum, a range or type error is still a TYPE-ERROR, a
;;; function that returns other than one value, or calls itself, keeps its ordinary entry.

(defun %tar-sig (name) (dotcl::%typed-entry-signature (fdefinition name)))
(defun %tar-bytes (thunk)
  (funcall thunk)
  (min-allocated-bytes-logged thunk 3))

(defun %tar-low (a b) (declare (type fixnum a b)) (logand (+ a b) 255))
(defun %tar-sum (a b) (declare (type fixnum a b)) (+ a b))
(defun %tar-small (a b) (declare (type (integer 0 3) a) (type fixnum b)) (+ a b))
(defun %tar-values (a b) (declare (type fixnum a b)) (values a (+ a b) 3))
(defun %tar-floor (a b) (declare (type fixnum a b)) (floor (+ a b) 7))
(defun %tar-rec (a b) (declare (type fixnum a b)) (if (< a 1) b (+ 1 (%tar-rec (- a 1) b))))

(deftest-emitting-only typed-entry-all-raw.signatures
  (mapcar #'%tar-sig '(%tar-low %tar-sum %tar-small %tar-values %tar-floor %tar-rec))
  ("LL>O" "LL>O" "LL>O" nil nil "LO>O"))

(defun %tar-loop (n)
  (declare (type fixnum n))
  (let ((k 1000000) (s 0)) (declare (type fixnum k s))
    (dotimes (i n) (incf s (%tar-low k 3)) (incf k 7))
    s))

(deftest-compiled-only typed-entry-all-raw.no-allocation
  (list (< (%tar-bytes (lambda () (%tar-loop 100000))) 100000)
        (%tar-loop 10))
  (t 985))

(defmacro %tar-err (form)
  `(handler-case ,form (type-error (c) (list :type-error (type-error-datum c))) (error (c) (list :error (type-of c)))))

(defun %tar-call-small (a b) (declare (type fixnum a b)) (%tar-small a b))
(defun %tar-call-small3 (a b) (declare (type fixnum a b) (optimize (safety 3))) (%tar-small a b))

(deftest typed-entry-all-raw.values
  (list (%tar-low 5 6) (%tar-sum 1 2)
        (%tar-sum most-positive-fixnum 1) (%tar-sum most-negative-fixnum -1)
        (%tar-small 3 4) (%tar-call-small 0 5) (%tar-call-small3 2 2)
        (%tar-err (%tar-call-small 4 1)) (%tar-err (%tar-call-small -1 1)) (%tar-err (%tar-call-small3 9 1))
        (%tar-err (%tar-small 'a 1)) (%tar-err (%tar-small 1 1.5)) (%tar-err (%tar-sum (expt 2 70) 1))
        (multiple-value-list (%tar-values 1 2)) (multiple-value-list (%tar-floor 20 1))
        (%tar-rec 1000 0) (%tar-rec 2000 1)
        (funcall #'%tar-sum 3 4) (apply #'%tar-sum '(5 6)) (mapcar #'%tar-low '(1 2 3) '(4 5 6)))
  (11 3 #.(1+ most-positive-fixnum) #.(1- most-negative-fixnum)
   7 5 4
   (:type-error 4) (:type-error -1) (:type-error 9)
   (:type-error a) (:type-error 1.5) (:type-error 1180591620717411303424)
   (1 3 3) (3 0)
   1000 2001
   7 11 (5 7 9)))

(defun %tar-redef (a b) (declare (type fixnum a b)) (+ a b))
(defun %tar-redef-caller (a b) (declare (type fixnum a b)) (%tar-redef a b))

(deftest-compiled-only typed-entry-all-raw.redefinition
  (list (%tar-sig '%tar-redef) (%tar-redef-caller 1 2)
        (progn (eval '(defun %tar-redef (a b) (* a b))) (%tar-sig '%tar-redef))
        (%tar-redef-caller 3 4)
        (progn (eval '(defun %tar-redef (a b) (declare (type (integer 0 9) a) (type fixnum b)) (- a b)))
               (%tar-sig '%tar-redef))
        (%tar-redef-caller 5 1) (%tar-err (%tar-redef-caller 10 1)))
  ("LL>O" 3 nil 12 "LL>O" 4 (:type-error 10)))

(defun %tar-traced (a b) (declare (type fixnum a b)) (+ a b))
(defun %tar-traced-caller (a b) (declare (type fixnum a b)) (%tar-traced a b))
(deftest typed-entry-all-raw.trace
  (let ((out (make-string-output-stream)))
    (list (%tar-traced-caller 1 2)
          (progn (eval '(trace %tar-traced)) (let ((*trace-output* out)) (%tar-traced-caller 3 4)))
          (progn (eval '(untrace %tar-traced)) (%tar-traced-caller 5 6))
          (plusp (length (get-output-stream-string out)))))
  (3 7 11 t))

(deftest typed-entry-all-raw.threads
  (progn
    (require "dotcl-thread")
    (let* ((results (make-array 4 :initial-element nil))
           (ths (loop for k below 4
                      collect (let ((k k))
                                (funcall (intern "MAKE-THREAD" "DOTCL-THREAD")
                                         (lambda () (setf (svref results k) (loop repeat 20 sum (%tar-loop 1000)))))))))
      (dolist (th ths) (funcall (intern "THREAD-JOIN" "DOTCL-THREAD") th))
      (coerce results 'list)))
  (#1=#.(let ((k 1000000) (s 0)) (dotimes (i 1000) (incf s (logand (+ k 3) 255)) (incf k 7)) (* 20 s))
   #1# #1# #1#))
