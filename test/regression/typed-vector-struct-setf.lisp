;;; (SETF (ACC OBJ) V) on a slot of a (:TYPE (VECTOR (UNSIGNED-BYTE 64))) structure is the AREF store the
;;; setter computes: the value is not boxed for a call to (SETF ACC) (8 boxed words per SHA-512 block).

(defstruct (%tvs-regs (:type (vector (unsigned-byte 64))) (:constructor %tvs-make ()))
  (a 0) (b 0) (c 0))
(deftype %tvs-regs () '(simple-array (unsigned-byte 64) (3)))

(defstruct (%tvs-mixed (:type vector) (:constructor %tvs-make-mixed ()))
  (n 0 :type fixnum) (x nil) (k 5 :read-only t))

(defun %tvs-step (r)
  (declare (type %tvs-regs r))
  (let ((a (%tvs-regs-a r)) (b (%tvs-regs-b r)))
    (setf a (ldb (byte 64 0) (+ a b #x9e3779b97f4a7c15)))
    (setf (%tvs-regs-a r) a)
    (setf (%tvs-regs-b r) (ldb (byte 64 0) (+ b a)))
    (setf (%tvs-regs-c r) (logxor a b))
    nil))

(defun %tvs-bytes (n)
  (let ((r (%tvs-make)))
    (setf (%tvs-regs-a r) #xdeadbeefcafebabe (%tvs-regs-b r) #xfedcba9876543210)
    (dotimes (i 100) (%tvs-step r))
    (min-allocated-bytes-logged (lambda () (dotimes (i n) (%tvs-step r))
      ))))

(deftest-compiled-only typed-vector-struct-setf.no-allocation
  (< (%tvs-bytes 100000) 100000)
  t)

(deftest typed-vector-struct-setf.values
  (let ((r (%tvs-make)) (m (%tvs-make-mixed)))
    (list
     ;; the form's value is the stored value, also at the 2^64 boundary
     (setf (%tvs-regs-a r) #xffffffffffffffff)
     (setf (%tvs-regs-b r) 0)
     (incf (%tvs-regs-b r) 5)
     (setf (%tvs-regs-c r) (ldb (byte 64 0) (+ (%tvs-regs-a r) 2)))
     (coerce r 'list)
     ;; an out-of-range value still signals, as the AREF store does
     (handler-case (progn (setf (%tvs-regs-a r) (expt 2 64)) :stored) (error () :error))
     (handler-case (progn (setf (%tvs-regs-a r) -1) :stored) (error () :error))
     ;; typed slots keep the slot check; the object and value are evaluated in order
     (handler-case (progn (setf (%tvs-mixed-n m) 'a) :stored) (error () :error))
     (setf (%tvs-mixed-n m) 7)
     (let ((log nil))
       (setf (%tvs-regs-a (progn (push :obj log) r)) (progn (push :val log) 9))
       (nreverse log))))
  (#xffffffffffffffff 0 5 1 (#xffffffffffffffff 5 1) :error :error :error 7 (:obj :val)))
