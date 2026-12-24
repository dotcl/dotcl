;;; A fixnum variable captured by a local function that is lifted (the variable is passed as an extra
;;; parameter) stays a fixnum inside it, and a structure slot written (and fixnum (integer 0 *)) or
;;; (mod n) is stored raw like (integer 0 big): a loop started from the captured variable, and an INCF
;;; of such a slot, allocated a Fixnum per step before (chipz inflate: 1.4 per output byte).

(defstruct (%lc-st (:conc-name %lc-))
  (idx 0 :type (and fixnum (integer 0 *)))
  (u 0 :type (and fixnum unsigned-byte))
  (m 0 :type (mod 32768))
  (out (make-array 4 :element-type '(unsigned-byte 8)) :type (simple-array (unsigned-byte 8) (*))))

(defvar *%lc-out* (make-array 1100000 :element-type '(unsigned-byte 8)))

(defun %lc-fill (state n)
  (declare (type %lc-st state) (type fixnum n))
  (let ((index (%lc-idx state)))
    (flet ((frob (m)
             (declare (type fixnum m))
             (loop with output of-type (simple-array (unsigned-byte 8) (*)) = *%lc-out*
                   for i from index below (the fixnum (+ index m))
                   do (setf (aref output i) 1))))
      (frob n))))

(defun %lc-bytes (thunk)
  (funcall thunk)
  (min-allocated-bytes-logged thunk 3))

(deftest-compiled-only lifted-capture.loop-from-captured-fixnum
  (let ((s (make-%lc-st :idx 1000000)))
    (< (%lc-bytes (lambda () (%lc-fill s 50000))) 20000))
  t)

(defun %lc-slot-writes (s)
  (dotimes (k 50000) (setf (%lc-idx s) (+ 1000000 k) (%lc-u s) (+ 2000000 k))))

(deftest-compiled-only slot-type-and-fixnum.stored-raw
  (let ((s (make-%lc-st)))
    (< (%lc-bytes (lambda () (%lc-slot-writes s))) 20000))
  t)

(deftest slot-type-and-fixnum.checks-still-apply
  (let ((s (make-%lc-st)))
    (list (progn (setf (%lc-idx s) 5) (%lc-idx s))
          (handler-case (progn (setf (%lc-idx s) -1) :no-error) (type-error () :type-error))
          (handler-case (progn (setf (%lc-m s) 32768) :no-error) (type-error () :type-error))
          (progn (setf (%lc-m s) 32767) (%lc-m s))
          (handler-case (progn (setf (%lc-u s) 1.5) :no-error) (type-error () :type-error))))
  (5 :type-error :type-error 32767 :type-error))

(deftest lifted-capture.value
  (let ((s (make-%lc-st :idx 10)))
    (%lc-fill s 3)
    (list (aref *%lc-out* 9) (aref *%lc-out* 10) (aref *%lc-out* 12) (aref *%lc-out* 13)))
  (0 1 1 0))
