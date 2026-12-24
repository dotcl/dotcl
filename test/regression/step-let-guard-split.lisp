;;; An undeclared LET variable that the body only steps (INCF / DECF by a small constant) and whose init
;;; is only known to fit int64 (a structure slot of type (and fixnum (integer 0 *))) is a long slot on the
;;; fast path of a guarded copy of the body, so the step makes no Fixnum (chipz's ensure-bits allocated 24
;;; bytes a byte of input once the index passed 262144). Past the guard (an init beyond 2^40) the body runs
;;; as written, over generic arithmetic: the answers are the same, including the bignums.

(defstruct (%sg (:conc-name %sg-))
  (ii 0 :type (and fixnum (integer 0 *)))
  (nb 0 :type (integer 0 32))
  (bits 0 :type (unsigned-byte 32))
  (input (make-array 1 :element-type '(unsigned-byte 8)) :type (simple-array (unsigned-byte 8) (*))))

(defun %sg-ensure (n s)
  (declare (type (integer 0 32) n) (type %sg s))
  (let ((bits (%sg-bits s)) (n-bits (%sg-nb s)) (input-index (%sg-ii s)))
    (declare (type (unsigned-byte 32) bits))
    (loop while (< n-bits n)
          do (let ((byte (aref (%sg-input s) input-index)))
               (declare (type (unsigned-byte 8) byte))
               (setf bits (logand #xffffffff (logior (ash byte n-bits) bits)))
               (incf n-bits 8) (incf input-index))
          finally (setf (%sg-bits s) bits (%sg-nb s) n-bits (%sg-ii s) input-index))))

(defun %sg-read (n s)
  (declare (type (integer 0 32) n) (type %sg s))
  (setf (%sg-bits s) (ash (%sg-bits s) (- n)))
  (decf (%sg-nb s) n))

(defun %sg-bytes (n)
  (let ((s (make-%sg :ii 300000 :input (make-array 400000 :element-type '(unsigned-byte 8) :initial-element 7))))
    (dotimes (k 100) (%sg-ensure 8 s) (%sg-read 8 s))
    (let ((b0 (dotnet:static "System.GC" "GetAllocatedBytesForCurrentThread")))
      (dotimes (k n) (%sg-ensure 8 s) (%sg-read 8 s))
      (- (dotnet:static "System.GC" "GetAllocatedBytesForCurrentThread") b0))))

(deftest-compiled-only step-let-guard.no-allocation-per-step
  (< (%sg-bytes 50000) 100000)
  t)

(deftest step-let-guard.values
  (let ((s (make-%sg :ii 5 :input (coerce '(0 1 2 3 4 5 6 7 8 9 10 11) '(simple-array (unsigned-byte 8) (*))))))
    (%sg-ensure 16 s)
    (list (%sg-ii s) (%sg-nb s) (%sg-bits s)))
  (7 16 #x0605))

;;; The counter crosses fixnum range: the init is past the guard, so the generic copy runs and makes a bignum.
(defun %sg-count (s k)
  (declare (type %sg s) (type fixnum k))
  (let ((i (%sg-ii s)))
    (dotimes (j k) (incf i 3))
    i))

(defun %sg-count-down (s k)
  (declare (type %sg s) (type fixnum k))
  (let ((i (%sg-ii s)))
    (dotimes (j k) (decf i 7))
    i))

(deftest step-let-guard.boundaries
  (let ((s (make-%sg)))
    (flet ((at (v k) (setf (%sg-ii s) v) (%sg-count s k)))
      (list (at 0 10)
            (at (expt 2 40) 5)
            (at (1+ (expt 2 40)) 5)
            (at (expt 2 62) 3)
            (at (- (expt 2 63) 2) 3)
            (at (1- (expt 2 63)) 2)
            (at (- (1- (expt 2 63)) 5) 1)
            (progn (setf (%sg-ii s) (1- (expt 2 63))) (%sg-count-down s 2))
            (progn (setf (%sg-ii s) 3) (%sg-count-down s 2)))))
  (30 1099511627791 1099511627792 4611686018427387913 9223372036854775815 9223372036854775813
   9223372036854775805 9223372036854775793 -11))

;;; More than one update site, and a loop that stops partway.
(defun %sg-multi (s)
  (declare (type %sg s))
  (let ((i (%sg-ii s)) (n 0))
    (loop (when (> n 6) (return))
          (incf i 5) (incf n)
          (when (evenp n) (decf i 2)))
    (list i n)))

(deftest step-let-guard.several-updates
  (let ((s (make-%sg)))
    (list (progn (setf (%sg-ii s) 100) (%sg-multi s))
          (progn (setf (%sg-ii s) (- (1- (expt 2 63)) 4)) (%sg-multi s))))
  ((129 7) (9223372036854775832 7)))

;;; A captured variable is not stepped by this path; an unwind that reassigns the variable keeps its value.
(defun %sg-captured (s)
  (declare (type %sg s))
  (let ((i (%sg-ii s)) (fns '()))
    (push (lambda () (incf i 2)) fns)
    (funcall (car fns)) (funcall (car fns))
    i))

(defun %sg-unwind (s)
  (declare (type %sg s))
  (let ((i (%sg-ii s)))
    (catch 'done
      (unwind-protect (progn (incf i 4) (throw 'done nil))
        (incf i 100)))
    i))

(deftest step-let-guard.capture-and-unwind
  (let ((s (make-%sg)))
    (setf (%sg-ii s) (1- (expt 2 63)))
    (list (%sg-captured s) (%sg-unwind s)
          (progn (setf (%sg-ii s) 10) (%sg-unwind s))))
  (9223372036854775811 9223372036854775911 114))

;;; A value assigned from an expression that is not a step is not touched.
(defun %sg-assign (s x)
  (declare (type %sg s))
  (let ((i (%sg-ii s)))
    (setq i (+ x i))
    (incf i 1)
    i))

(deftest step-let-guard.non-step-assignment
  (let ((s (make-%sg)))
    (setf (%sg-ii s) (1- (expt 2 63)))
    (list (%sg-assign s 5) (%sg-assign s (expt 2 70))))
  (9223372036854775813 1189814992754266079232))
