;;; Work done lazily instead of at start-up must still happen on first use:
;;; the bignum window self-check (LDB / DPB of a bignum) and the per-readtable
;;; copy of dispatch tables. Expected values are SBCL's.

(defun %slc-ref-ldb (size pos n) (logand (ash n (- pos)) (1- (ash 1 size))))

(deftest startup-lazy-checks.ldb-bignum-windows
  (let ((bad 0))
    (dolist (bits '(63 64 65 96 128 200 521))
      (dolist (n (list (+ (ash 1 bits) 12345) (- (+ (ash 1 bits) 12345)) (ash 1 bits) (- (ash 1 bits))
                       (1- (ash 1 bits)) (- (1- (ash 1 bits)))))
        (dolist (pos '(0 1 31 32 33 63 64 65 127 128 200 521 700))
          (dolist (size '(1 8 33 64))
            (unless (= (ldb (byte size pos) n) (%slc-ref-ldb size pos n)) (incf bad))))))
    bad)
  0)

(deftest startup-lazy-checks.readtable-own-dispatch-tables
  (let* ((rt (copy-readtable))
         (orig (copy-readtable)))
    (set-dispatch-macro-character #\# #\Z (lambda (s c n) (declare (ignore s c n)) 42) rt)
    (list (let ((*readtable* rt)) (read-from-string "#Z"))
          (let ((*readtable* orig)) (handler-case (read-from-string "#Z") (error () :error)))
          (let ((*readtable* rt)) (read-from-string "#x1F"))))
  (42 :error 31))
