;;; (TYPEP X '(MOD N)) is answered by a test built once, like (INTEGER 0 N-1): it went through the general TYPEP, which made
;;; boxes on every call (ironclad checks INDEX = (MOD ARRAY-DIMENSION-LIMIT) arguments in every digest and HMAC step).
;;; REPLACE with :START1 :END1 :START2 :END2 whose values are raw integers copies a block without boxing the four bounds
;;; (ironclad COPY-BLOCK in every CBC block). Same answers, same errors.

(deftype %ix-index () '(mod 2147483647))

(defun %ix-run (n)
  (declare (type fixnum n))
  (let ((vec (make-array 64 :initial-element 5)) (c 0))
    (declare (type fixnum c))
    (dotimes (i n) (when (typep (svref vec (logand i 63)) '%ix-index) (incf c)))
    c))

(defun %ix-check (x) (check-type x %ix-index) x)

(defun %ix-bytes (thunk)
  (funcall thunk)
  (min-allocated-bytes-logged thunk 3))

(deftest-compiled-only mod-typep.no-allocation
  (< (%ix-bytes (lambda () (%ix-run 100000))) 100000)
  t)

(deftest mod-typep.values
  (list (typep 0 '%ix-index) (typep 2147483646 '%ix-index) (typep 2147483647 '%ix-index) (typep -1 '%ix-index)
        (typep (expt 2 70) '%ix-index) (typep 1.0 '%ix-index) (typep nil '%ix-index) (typep "a" '%ix-index)
        (typep 0 '(mod 1)) (typep 1 '(mod 1)) (typep 255 '(mod 256)) (typep 256 '(mod 256))
        (typep (1- (expt 2 70)) `(mod ,(expt 2 70))) (typep (expt 2 70) `(mod ,(expt 2 70)))
        (typep 3 '(or null (mod 4))) (typep 4 '(or null (mod 4))) (typep nil '(or null (mod 4)))
        (typep 3 '(and (mod 10) (integer 3 5))) (typep 6 '(and (mod 10) (integer 3 5))))
  (t t nil nil nil nil nil nil t nil t nil t nil t nil t t nil))

(deftest mod-typep.check-type
  (list (%ix-check 5) (handler-case (%ix-check -1) (type-error () :type-error))
        (handler-case (%ix-check 2147483647) (type-error () :type-error))
        (handler-case (%ix-check 'a) (type-error () :type-error)))
  (5 :type-error :type-error :type-error))

(defun %rb-copy (dst src s1 e1 s2 e2)
  (declare (type (simple-array (unsigned-byte 8) (*)) dst src) (type (integer 0 2000000) s1 e1 s2 e2))
  (replace dst src :start1 s1 :end1 e1 :start2 s2 :end2 e2))

(defun %rb-copy-e1 (dst src s1 e1)
  (declare (type (simple-array (unsigned-byte 8) (*)) dst src) (type (integer 0 2000000) s1 e1))
  (replace dst src :start1 s1 :end1 e1))

(defun %rb-copy-e2 (dst src s2 e2)
  (declare (type (simple-array (unsigned-byte 8) (*)) dst src) (type (integer 0 2000000) s2 e2))
  (replace dst src :end2 e2 :start2 s2))

(defvar *%rb-dst* (make-array 600000 :element-type '(unsigned-byte 8) :initial-element 0))
(defvar *%rb-src* (make-array 600000 :element-type '(unsigned-byte 8) :initial-element 9))

(defun %rb-copy-n (dst src s1 s2 n)
  (declare (type (simple-array (unsigned-byte 8) (*)) dst src) (type (integer 0 2000000) s1 s2 n))
  (replace dst src :start1 s1 :end1 (+ s1 n) :start2 s2 :end2 (+ s2 n)))

(defun %rb-run (n)
  (declare (type fixnum n))
  (dotimes (i n) (%rb-copy-n *%rb-dst* *%rb-src* 300000 400000 16))
  (dotimes (i n) (%rb-copy-e1 *%rb-dst* *%rb-src* 500000 500016))
  (dotimes (i n) (%rb-copy-e2 *%rb-dst* *%rb-src* 350000 350016))
  n)

(deftest-compiled-only replace-bounds.no-allocation
  (< (%ix-bytes (lambda () (%rb-run 30000))) 100000)
  t)

(defun %rb-generic (dst src &rest keys) (apply #'replace dst src keys) dst)

(defun %rb-u8 (n &optional (f #'identity))
  (let ((v (make-array n :element-type '(unsigned-byte 8)))) (dotimes (i n) (setf (aref v i) (funcall f i))) v))

(deftest replace-bounds.values
  (flet ((same (s1 e1 s2 e2)
           (let ((a (%rb-u8 12 (lambda (i) (* i 3)))) (b (%rb-u8 12 (lambda (i) (+ 100 i))))
                 (c (%rb-u8 12 (lambda (i) (* i 3)))))
             (%rb-copy a (%rb-u8 12 (lambda (i) (+ 100 i))) s1 e1 s2 e2)
             (%rb-generic c b :start1 s1 :end1 e1 :start2 s2 :end2 e2)
             (equalp a c))))
    (list (same 0 12 0 12) (same 0 0 0 0) (same 12 12 12 12) (same 3 5 7 12) (same 3 12 0 4) (same 0 6 6 12)
          (same 1 2 3 4) (same 11 12 0 12) (same 0 12 11 12) (same 5 5 0 12) (same 0 12 5 5)))
  (t t t t t t t t t t t))

(deftest replace-bounds.same-array-overlap
  (let ((a (%rb-u8 10 #'identity)) (b (%rb-u8 10 #'identity)))
    (%rb-copy a a 2 8 0 6)
    (%rb-generic b b :start1 2 :end1 8 :start2 0 :end2 6)
    (list (coerce a 'list) (equalp a b)))
  ((0 1 0 1 2 3 4 5 8 9) t))

(deftest replace-bounds.other-sequences
  (list (let ((s (make-string 6 :initial-element #\-)) (e 4) (b 2)) (declare (fixnum e b)) (replace s "abcdef" :start1 1 :end1 e :start2 b :end2 6) s)
        (let ((s (make-string 6 :initial-element #\-)) (e 4) (b 1)) (declare (fixnum e b)) (replace s "abcdef" :start1 b :end1 e :start2 b :end2 e) s)
        (let ((s (make-array 5 :initial-element 0)) (e 3) (b 1)) (declare (fixnum e b)) (replace s #(1 2 3 4 5) :start1 b :end1 e :start2 b :end2 e) (coerce s 'list))
        (let ((s (list 0 0 0 0 0)) (e 3) (b 1)) (declare (fixnum e b)) (replace s '(1 2 3 4 5) :start1 b :end1 e :start2 b :end2 e))
        (let ((s (make-array 5 :element-type 'character :initial-element #\-)) (e 3) (b 1)) (declare (fixnum e b)) (replace s "abcde" :start1 b :end1 e :start2 b :end2 e) (coerce s 'string)))
  ("-cde--" "-bcd--" (0 2 3 0 0) (0 2 3 0 0) "-bc--"))

(defun %rb-bad (s1 e1 s2 e2)
  (declare (type (integer 0 2000000) s1 e1 s2 e2))
  (handler-case (progn (%rb-copy (%rb-u8 8) (%rb-u8 8) s1 e1 s2 e2) :ok) (error () :error)))

(deftest replace-bounds.errors
  (list (%rb-bad 0 9 0 8) (%rb-bad 0 8 0 9) (%rb-bad 5 4 0 8) (%rb-bad 0 8 5 4) (%rb-bad 9 9 0 8) (%rb-bad 0 8 9 9)
        (%rb-bad 0 8 0 8) (%rb-bad 8 8 8 8))
  (:error :error :error :error :error :error :ok :ok))
