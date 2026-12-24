;;; A declared FIXNUM or (UNSIGNED-BYTE 64) variable assigned an IF whose arms are integer arithmetic keeps
;;; the value raw across the join (no object per assignment), and EVENP / ODDP of such a variable test
;;; its low bit without building T or NIL. The values, the wrap of LDB, and the errors are the generic ones.

(defun %tia-ref-step (n) (if (evenp n) (ash n -1) (+ (* 3 n) 1)))

(defun %tia-chain-ref (n0 limit)
  (let ((n n0) (steps 0))
    (loop until (or (= n 1) (>= steps limit)) do (setq n (%tia-ref-step n)) (incf steps))
    (list n steps)))

(defun %tia-chain-fix (n0 limit)
  (declare (type fixnum n0 limit))
  (let ((n n0) (steps 0))
    (declare (type fixnum n steps))
    (loop until (or (= n 1) (>= steps limit)) do (setq n (if (evenp n) (ash n -1) (+ (* 3 n) 1))) (incf steps))
    (list n steps)))

(defun %tia-chain-fix-odd (n0 limit)
  (declare (type fixnum n0 limit))
  (let ((n n0) (steps 0))
    (declare (type fixnum n steps))
    (loop until (or (= n 1) (>= steps limit)) do (setq n (if (oddp n) (+ (* 3 n) 1) (ash n -1))) (incf steps))
    (list n steps)))

(defun %tia-chain-u64 (n0 limit)
  (declare (type (unsigned-byte 64) n0) (type fixnum limit))
  (let ((n n0) (steps 0))
    (declare (type (unsigned-byte 64) n) (type fixnum steps))
    (loop until (or (= n 1) (>= steps limit))
          do (setq n (if (evenp n) (ash n -1) (ldb (byte 64 0) (+ (* 3 n) 1)))) (incf steps))
    (list n steps)))

(defun %tia-chain-u64-ref (n0 limit)
  (let ((n n0) (steps 0))
    (loop until (or (= n 1) (>= steps limit))
          do (setq n (if (evenp n) (ash n -1) (ldb (byte 64 0) (+ (* 3 n) 1)))) (incf steps))
    (list n steps)))

(deftest typed-if-assignment.fixnum-chains
  (loop for n0 in '(1 2 3 7 27 97 871 6171 77031 837799 4611686018427387 (* 99 99999))
        for n = (if (consp n0) 9899901 n0)
        always (and (equal (%tia-chain-fix n 100000) (%tia-chain-ref n 100000))
                    (equal (%tia-chain-fix-odd n 100000) (%tia-chain-ref n 100000))))
  t)

(deftest typed-if-assignment.u64-chains
  (loop for n0 in (list 1 2 3 27 837799 (expt 2 62) (1- (expt 2 63)) (expt 2 63) (+ (expt 2 63) 1) (1- (expt 2 64)) (- (expt 2 64) 2))
        always (equal (%tia-chain-u64 n0 3000) (%tia-chain-u64-ref n0 3000)))
  t)

(defun %tia-parity (x) (declare (type fixnum x)) (list (evenp x) (oddp x) (if (evenp x) :e :o) (if (oddp x) :o :e)))
(defun %tia-parity-u64 (x) (declare (type (unsigned-byte 64) x)) (list (evenp x) (oddp x) (if (evenp x) :e :o) (if (oddp x) :o :e)))

(deftest typed-if-assignment.parity-extremes
  (list (mapcar #'%tia-parity (list 0 1 -1 -2 2 most-positive-fixnum most-negative-fixnum (1- most-positive-fixnum)))
        (mapcar #'%tia-parity-u64 (list 0 1 2 (expt 2 63) (1+ (expt 2 63)) (1- (expt 2 64)) (- (expt 2 64) 2))))
  (((t nil :e :e) (nil t :o :o) (nil t :o :o) (t nil :e :e) (t nil :e :e) (nil t :o :o) (t nil :e :e) (t nil :e :e))
   ((t nil :e :e) (nil t :o :o) (t nil :e :e) (t nil :e :e) (nil t :o :o) (nil t :o :o) (t nil :e :e))))

(defun %tia-nested (n) (declare (type fixnum n))
  (let ((r 0)) (declare (type fixnum r))
    (setq r (if (< n 0) (if (evenp n) (- n) (* 2 n)) (if (> n 100) (+ (* 3 n) 7) (if (oddp n) n (ash n 1)))))
    r))

(deftest typed-if-assignment.nested-arms
  (mapcar #'%tia-nested '(-4 -3 0 1 2 100 101 3074457345618258000 -4611686018427387904))
  (4 -6 0 1 4 200 310 9223372036854774007 4611686018427387904))

(defun %tia-fix-overflow (n) (declare (type fixnum n))
  (let ((r 0)) (declare (type fixnum r)) (setq r (if (evenp n) (ash n -1) (* 3 n))) r))
(defun %tia-fix-not-integer (n) (declare (type fixnum n))
  (let ((r 0)) (declare (type fixnum r)) (setq r (if (evenp n) 1 (if (oddp n) "x" 2))) r))

(deftest-compiled-only typed-if-assignment.errors
  (flet ((err (thunk) (handler-case (funcall thunk) (type-error () :type-error) (error () :error))))
    (list (err (lambda () (%tia-fix-overflow 4)))
          (err (lambda () (%tia-fix-overflow 3)))
          (err (lambda () (%tia-fix-overflow (1- (expt 2 61)))))
          (err (lambda () (%tia-fix-overflow most-positive-fixnum)))
          (err (lambda () (%tia-fix-not-integer 2)))
          (err (lambda () (%tia-fix-not-integer 3)))))
  (2 9 6917529027641081853 :type-error 1 :type-error))

(defun %tia-run (start steps)
  (declare (type fixnum start steps))
  (let ((n start) (acc 0)) (declare (type fixnum n acc))
    (dotimes (i steps) (setq n (if (evenp n) (ash n -1) (+ (* 3 n) 1))) (incf acc (logand n 7)))
    (list n acc)))

(deftest-compiled-only typed-if-assignment.no-boxing
  (progn
    (%tia-run 77671 1000)
    ;; the chain from 77671 stays above 262144 for most steps: an object per assignment before
    (list (equal (%tia-run 77671 1000) (let ((n 77671) (acc 0)) (dotimes (i 1000) (setq n (%tia-ref-step n)) (incf acc (logand n 7))) (list n acc)))
          (< (min-allocated-bytes (lambda () (dotimes (i 100) (%tia-run 77671 1000)))) 20000)))
  (t t))

(defun %tia-chain-fix-safety0 (n0 limit)
  (declare (type fixnum n0 limit) (optimize (safety 0) (speed 3)))
  (let ((n n0) (steps 0))
    (declare (type fixnum n steps))
    (loop until (or (= n 1) (>= steps limit)) do (setq n (if (evenp n) (ash n -1) (+ (* 3 n) 1))) (incf steps))
    (list n steps)))

(deftest typed-if-assignment.safety-0-and-1
  (loop for n in '(1 3 27 871 837799)
        always (and (equal (%tia-chain-fix-safety0 n 100000) (%tia-chain-ref n 100000))
                    (equal (%tia-chain-fix n 100000) (%tia-chain-ref n 100000))))
  t)
