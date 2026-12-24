;;; Reading and writing the boxed slots of structures whose representation the compiler knows (a plain
;;; array-backed structure with raw slots, or one with up to four slots some of them raw) takes the
;;; representation from the compiled accessor, not from a second test of the instance: values, stores,
;;; and the answers after warming the accessors and compiling new code.

(defstruct (ssm-r (:constructor make-ssm-r ())) (n 5 :type fixnum) (b1 "one") (m 6 :type fixnum) (b2 "two") (b3 "three"))
(defstruct (ssm-rb (:constructor make-ssm-rb ())) (n 7 :type fixnum) (s "x") (m 9 :type fixnum))

(defun ssm-read-r (o) (declare (type ssm-r o)) (list (ssm-r-b1 o) (ssm-r-b2 o) (ssm-r-b3 o) (ssm-r-n o) (ssm-r-m o)))
(defun ssm-read-rb (o) (declare (type ssm-rb o)) (list (ssm-rb-s o) (ssm-rb-n o) (ssm-rb-m o)))
(defun ssm-write-r (o v) (declare (type ssm-r o)) (setf (ssm-r-b3 o) v (ssm-r-b1 o) (list v)) o)
(defun ssm-write-rb (o v) (declare (type ssm-rb o)) (setf (ssm-rb-s o) v) o)

(defun ssm-warm (n)
  (declare (fixnum n))
  (let ((r (make-ssm-r)) (rb (make-ssm-rb)) (x 0))
    (declare (fixnum x))
    (dotimes (i n)
      (when (ssm-read-r r) (incf x))
      (when (ssm-read-rb rb) (incf x))
      (ssm-write-r r i)
      (ssm-write-rb rb i))
    x))

(deftest struct-slot-masked-representation.reads
  (list (ssm-read-r (make-ssm-r)) (ssm-read-rb (make-ssm-rb)))
  (("one" "two" "three" 5 6) ("x" 7 9)))

(deftest struct-slot-masked-representation.writes
  (let ((r (ssm-write-r (make-ssm-r) :v)) (rb (ssm-write-rb (make-ssm-rb) "new")))
    (list (ssm-r-b3 r) (ssm-r-b1 r) (ssm-r-b2 r) (ssm-rb-s rb) (ssm-rb-n rb)))
  (:v (:v) "two" "new" 7))

(deftest-compiled-only struct-slot-masked-representation.after-warming-and-fresh-code
  (progn
    (ssm-warm 30000)
    (let ((fresh (compile nil '(lambda (a b) (declare (type ssm-r a) (type ssm-rb b))
                                (setf (ssm-r-b2 a) 22 (ssm-rb-s b) 33)
                                (list (ssm-r-b1 a) (ssm-r-b2 a) (ssm-r-b3 a) (ssm-r-m a) (ssm-rb-s b) (ssm-rb-m b))))))
      (funcall fresh (make-ssm-r) (make-ssm-rb))))
  ("one" 22 "three" 6 33 9))

(deftest struct-slot-masked-representation.wrong-type-is-an-error
  (list (handler-case (ssm-read-r (make-ssm-rb)) (error () :error))
        (handler-case (ssm-write-rb (make-ssm-r) 1) (error () :error)))
  (:error :error))
